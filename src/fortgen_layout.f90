module fortgen_layout
    !! Line layout for generated Fortran.
    !!
    !! Generated statements are long. A chain rule over a handful of operations,
    !! or an expanded polynomial, passes 132 columns routinely - and an
    !! over-long line is not valid Fortran, so continuation is a correctness
    !! requirement rather than a matter of taste.
    !!
    !! The one rule that is easy to get wrong: a break must never land inside a
    !! token. Splitting `a ** b` between its asterisks, or a numeric literal
    !! anywhere, produces text that either fails to compile or - worse - parses
    !! as something else.
    use fortgen_buffer, only: buffer_t
    implicit none
    private

    public :: put_wrapped, indent_of, DEFAULT_LINE_LIMIT, wrap_fortran_source, wrap_c_source
    public :: rename_identifiers, indent_fortran_blocks, indent_c_blocks

    !! The standard allows 132 columns. Stopping well short leaves room for
    !! indentation and the trailing ampersand, and keeps generated code
    !! readable in a side-by-side review.
    integer, parameter :: DEFAULT_LINE_LIMIT = 88

contains

    function wrap_fortran_source(text) result(wrapped)
        !! Apply statement layout to a complete free-form source, including
        !! OpenMP/OpenACC sentinels and ordinary provenance comments.
        character(*), intent(in) :: text
        character(:), allocatable :: wrapped, line, indent, sentinel
        type(buffer_t) :: out
        integer :: first, last, body, cut, room

        first = 1
        do while (first <= len(text))
            last = index(text(first:), new_line("a"))
            if (last == 0) then
                last = len(text) + 1
            else
                last = first + last - 1
            end if
            line = text(first:last - 1)
            body = verify(line, " ")
            if (body == 0) then
                call out%line(line)
            else
                indent = line(:body - 1)
                line = line(body:)
                if (index(line, "!$omp") == 1 .or. &
                    index(line, "!$acc") == 1) then
                    sentinel = line(:5)
                    call put_wrapped(out, indent, line, &
                        continuation=sentinel//"& ")
                else if (index(line, "!GCC$") == 1) then
                    ! GCC attributes have no free-form continuation syntax.
                    call out%line(indent//line)
                else if (line(:1) == "!") then
                    room = DEFAULT_LINE_LIMIT - len(indent)
                    do while (len(line) > room)
                        cut = scan(line(:room), " ", back=.true.)
                        if (cut <= 1) cut = room
                        call out%line(indent//line(:cut))
                        line = "! "//trim(adjustl(line(cut + 1:)))
                    end do
                    call out%line(indent//line)
                else
                    call put_wrapped(out, indent, line)
                end if
            end if
            first = last + 1
        end do
        wrapped = out%str()
        first = 1
        do while (first <= len(wrapped))
            last = index(wrapped(first:), new_line("a"))
            if (last == 0) last = len(wrapped) - first + 2
            if (last - 1 > 132) &
                error stop "Fortran layout: unbreakable token exceeds 132 columns"
            first = first + last
        end do
    end function wrap_fortran_source

    subroutine put_wrapped(b, indent, line, limit, continuation)
        !! Append one statement, continuing it before the column limit.
        type(buffer_t), intent(inout) :: b
        character(len=*), intent(in) :: indent, line
        !! Column limit, default `DEFAULT_LINE_LIMIT`.
        integer, intent(in), optional :: limit
        character(*), intent(in), optional :: continuation
        character(:), allocatable :: prefix
        integer :: start, remaining, room, cut, cols

        cols = DEFAULT_LINE_LIMIT
        if (present(limit)) cols = limit

        prefix = "    "
        if (present(continuation)) prefix = continuation
        room = cols - len(indent)
        if (room < 16) room = 16
        if (len(line) <= room) then
            call b%line(indent//line)
            return
        end if

        start = 1
        do
            ! Continuation lines carry four more columns of indentation.
            if (start > 1) room = max(16, cols - len(indent) - len(prefix))
            remaining = len(line) - start + 1
            if (remaining <= room) then
                call b%line(indent//prefix//line(start:))
                return
            end if
            cut = break_point(line, start, start + room - 3)
            if (cut < start) then
                ! No safe break exists: emitting an over-long line is wrong, but
                ! so is splitting a token, and a single unbreakable token is the
                ! generator's problem to report rather than this module's to
                ! silently corrupt.
                call b%line(indent//line(start:))
                return
            end if
            if (start == 1) then
                call b%line(indent//line(start:cut)//" &")
            else
                call b%line(indent//prefix//line(start:cut)//" &")
            end if
            start = cut + 1
            do while (start <= len(line))
                if (line(start:start) /= " ") exit
                start = start + 1
            end do
        end do
    end subroutine put_wrapped

    function wrap_c_source(text) result(wrapped)
        !! Break the long lines of C-like source, except comments and directives.
        character(*), intent(in) :: text
        character(:), allocatable :: wrapped, line
        type(buffer_t) :: out
        integer :: first, last, body, start, room, cut

        first = 1
        do while (first <= len(text))
            last = index(text(first:), new_line("a"))
            last = merge(len(text) + 1, first + last - 1, last == 0)
            line = text(first:last - 1)
            first = last + 1
            body = max(1, verify(line, " "))
            if (len(line) <= DEFAULT_LINE_LIMIT) then
                call out%line(line)
                cycle
            end if
            if (index("#/", line(body:body)) > 0) then
                call out%line(line)
                cycle
            end if
            start = body
            room = DEFAULT_LINE_LIMIT - body + 1
            do while (len(line) - start + 1 > room)
                cut = break_point(line, start, start + room - 1)
                if (cut < start) exit
                call out%line(line(:body - 1)//repeat(" ", merge(0, 4, start == body))// &
                    trim(line(start:cut)))
                start = cut + verify(line(cut + 1:), " ")
            end do
            call out%line(line(:body - 1)//"    "//line(start:))
        end do
        wrapped = out%str()
    end function wrap_c_source

    integer function break_point(line, lo, hi) result(cut)
        !! Position at or before `hi` that a continuation may follow: the one inside the
        !! fewest parentheses in the second half of the line, and the last of these.
        !!
        !! Whitespace and commas qualify, and an opening parenthesis if that half has
        !! nothing else.
        !! In particular, `procedure_name(first_argument` may be longer than a
        !! line even though both identifiers satisfy Fortran's length limit.
        !! Never break inside a quoted literal, `**`, a number or an identifier.
        character(len=*), intent(in) :: line
        integer, intent(in) :: lo, hi
        integer :: i, top, depth, best, open
        character :: quote, current

        cut = lo - 1
        open = lo - 1
        depth = 0
        best = huge(best)
        top = min(hi, len(line))
        quote = " "
        i = lo
        do while (i <= top)
            current = line(i:i)
            if (quote /= " ") then
                if (current == quote) then
                    if (i < len(line)) then
                        if (line(i + 1:i + 1) == quote) then
                            i = i + 2
                            cycle
                        end if
                    end if
                    quote = " "
                end if
            else
                select case (current)
                case ("'", '"')
                    quote = current
                case (" ")
                    if (i > lo) call consider(i - 1)
                case (",")
                    call consider(i)
                case ("(")
                    open = i
                    depth = depth + 1
                case (")")
                    depth = depth - 1
                end select
            end if
            i = i + 1
        end do
        if (best == huge(best)) cut = max(cut, open)

    contains

        subroutine consider(at)
            integer, intent(in) :: at
            logical :: late

            late = 2*(at - lo) > top - lo
            if (.not. late) then
                if (best == huge(best)) cut = at
                return
            end if
            if (depth > best) return
            best = depth
            cut = at
        end subroutine consider

    end function break_point

    pure function indent_of(levels) result(s)
        !! `levels` of four-space indentation, the house style.
        integer, intent(in) :: levels
        character(len=:), allocatable :: s
        integer :: i

        s = ""
        do i = 1, levels
            s = s//"    "
        end do
    end function indent_of

    !> `text` with every identifier from(k) replaced by to(k), except `keep`.
    !> Numbers, quoted strings and members after `.` or `%` stay as they are.
    function rename_identifiers(text, from, to, keep) result(out)
        character(*), intent(in) :: text, from(:), to(:)
        character(*), intent(in), optional :: keep
        character(:), allocatable :: out
        ! Flang 23 keeps every `out = out//...` temporary on the stack until
        ! return, and a tensor schedule overflows the 8 MB main stack.
        type(buffer_t) :: b
        integer :: i, start, k
        character :: c, quote

        i = 1
        do while (i <= len(text))
            c = text(i:i)
            if (c == '"' .or. c == "'") then
                quote = c
                start = i
                i = i + 1
                do while (i <= len(text))
                    if (text(i:i) == quote) exit
                    i = i + 1
                end do
                call b%put(text(start:min(i, len(text))))
                i = i + 1
            else if (is_word(c) .and. .not. is_digit(c)) then
                start = i
                do while (i <= len(text))
                    if (.not. is_word(text(i:i))) exit
                    i = i + 1
                end do
                if (start > 1) then
                    if (text(start - 1:start - 1) == '.' .or. &
                        text(start - 1:start - 1) == '%') then
                        call b%put(text(start:i - 1))
                        cycle
                    end if
                end if
                do k = 1, size(from)
                    if (text(start:i - 1) == trim(from(k))) exit
                end do
                if (present(keep)) then
                    if (text(start:i - 1) == keep) k = size(from) + 1
                end if
                if (k <= size(from)) then
                    call b%put(trim(to(k)))
                else
                    call b%put(text(start:i - 1))
                end if
            else if (is_digit(c)) then
                start = i
                do while (i <= len(text))
                    if (.not. (is_word(text(i:i)) .or. text(i:i) == '.')) exit
                    i = i + 1
                end do
                call b%put(text(start:i - 1))
            else
                call b%put(c)
                i = i + 1
            end if
        end do
        out = b%str()
    end function rename_identifiers

    !> Fortran blocks indented by four spaces per level, module body excepted.
    !> Each line is one statement, without continuation.
    function indent_fortran_blocks(text) result(out)
        character(*), intent(in) :: text
        character(:), allocatable :: out, line
        type(buffer_t) :: b
        integer :: first, last, depth, level

        depth = 0
        first = 1
        do while (first <= len(text))
            last = index(text(first:), new_line('a'))
            if (last == 0) last = len(text) - first + 2
            line = trim(adjustl(text(first:first + last - 2)))
            first = first + last
            level = depth
            if (starts(line, 'end do') .or. starts(line, 'end if') .or. &
                starts(line, 'end subroutine')) then
                depth = depth - 1
                level = depth
            else if (starts(line, 'else')) then
                level = depth - 1
            end if
            call b%line(repeat(' ', 4*max(level, 0))//line)
            if (starts(line, 'do ') .or. (index(line, 'subroutine ') > 0 .and. &
                .not. starts(line, 'end') .and. .not. starts(line, '!')) .or. &
                (starts(line, 'if (') .and. ends(line, 'then'))) depth = depth + 1
        end do
        out = b%str()
    end function indent_fortran_blocks

    !> C blocks indented by four spaces per open brace.
    function indent_c_blocks(text) result(out)
        character(*), intent(in) :: text
        character(:), allocatable :: out, line
        type(buffer_t) :: b
        integer :: first, last, depth, level, k

        depth = 0
        first = 1
        do while (first <= len(text))
            last = index(text(first:), new_line('a'))
            if (last == 0) last = len(text) - first + 2
            line = trim(adjustl(text(first:first + last - 2)))
            first = first + last
            level = depth
            if (starts(line, '}')) level = depth - 1
            call b%line(repeat(' ', 4*max(level, 0))//line)
            do k = 1, len(line)
                if (line(k:k) == '{') depth = depth + 1
                if (line(k:k) == '}') depth = depth - 1
            end do
        end do
        out = b%str()
    end function indent_c_blocks

    pure logical function starts(line, word)
        character(*), intent(in) :: line, word
        starts = index(line, word) == 1
    end function starts

    pure logical function ends(line, word)
        character(*), intent(in) :: line, word
        ends = len(line) >= len(word)
        if (ends) ends = line(len(line) - len(word) + 1:) == word
    end function ends

    pure logical function is_word(c)
        character, intent(in) :: c
        is_word = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. &
            is_digit(c) .or. c == '_'
    end function is_word

    pure logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

end module fortgen_layout

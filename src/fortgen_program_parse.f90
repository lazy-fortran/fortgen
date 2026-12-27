module fortgen_program_parse
    !! Reader of kernel programs: scalar pointwise procedures in a subset of free-form
    !! Fortran, with derived types, constant-size arrays, IF, DO and EXIT. One module is
    !! read into a pool of nodes, which fortgen_program_flatten turns into straight code.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use fortgen_string, only: str_t, str, chars
    implicit none
    private

    public :: program_t, node_t, procedure_t, type_t, decl_t, constant_t
    public :: parse_program

    integer, parameter, public :: N_NAME = 1, N_REAL = 2, N_INT = 3, N_LOGICAL = 4, &
        N_REF = 5, N_MEMBER = 6, N_BINARY = 7, N_UNARY = 8, N_ARRAY = 9, N_RANGE = 10, &
        N_KEYWORD = 11, N_ASSIGN = 20, N_IF = 21, N_DO = 22, N_WHILE = 23, N_EXIT = 24, &
        N_CALL = 25

    !> One node. a, b and c are children, next is the sibling in a list. Binary and unary
    !> operators have their spelling in `name`, literals of a kind that in `kind`.
    type :: node_t
        integer :: what = 0, a = 0, b = 0, c = 0, next = 0, line = 0
        integer(int64) :: ival = 0
        character(:), allocatable :: name, kind
    end type node_t

    !> One declared entity. base is real, integer, logical or the name of a type, kind the
    !> text of its kind. shape heads the list of bounds, init is the initial value.
    type :: decl_t
        character(:), allocatable :: name, base, kind, intent
        integer :: shape = 0, init = 0, line = 0
        logical :: parameter = .false., table = .false.
    end type decl_t

    type :: constant_t
        type(decl_t) :: decl
    end type constant_t

    type :: type_t
        character(:), allocatable :: name
        type(decl_t), allocatable :: members(:)
    end type type_t

    type :: procedure_t
        character(:), allocatable :: name, result
        type(str_t), allocatable :: args(:)
        type(decl_t), allocatable :: decls(:)
        integer :: body = 0
        logical :: function = .false.
    end type procedure_t

    type :: program_t
        character(:), allocatable :: name
        type(node_t), allocatable :: nodes(:)
        integer :: n = 0
        type(decl_t), allocatable :: constants(:)
        type(type_t), allocatable :: types(:)
        type(procedure_t), allocatable :: procedures(:)
    end type program_t

    integer, parameter :: T_END = 0, T_NAME = 1, T_NUMBER = 2, T_OP = 3

    type :: token_t
        integer :: what = T_END
        character(:), allocatable :: text
    end type token_t

    type :: line_t
        character(:), allocatable :: text
        integer :: number = 0
    end type line_t

    type :: reader_t
        type(line_t), allocatable :: lines(:)
        integer :: at = 0, n_lines = 0
        type(token_t), allocatable :: tokens(:)
        integer :: pos = 1, n_tokens = 0
        logical :: ok = .true.
        character(:), allocatable :: message
    end type reader_t

contains

    !> Read the modules in `source`. Their declarations share one scope.
    subroutine parse_program(source, p, ok, message)
        character(*), intent(in) :: source
        type(program_t), intent(out) :: p
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(reader_t) :: r
        type(decl_t), allocatable :: found(:)
        character(:), allocatable :: word
        logical :: inside

        allocate (p%nodes(1024), p%constants(0), p%types(0), p%procedures(0))
        p%name = ''
        r%message = ''
        call split_lines(source, r)
        inside = .false.
        do while (next_line(r))
            word = token(r, 1)
            select case (word)
            case ('module')
                p%name = token(r, 2)
                inside = .false.
            case ('use', 'implicit', 'private', 'public')
            case ('contains')
                inside = .true.
            case ('end')
            case default
                if (inside) then
                    call read_procedure(r, p)
                else if (word == 'type' .and. token(r, 2) /= '(') then
                    call read_type(r, p)
                else
                    call read_declaration(r, p, found)
                    p%constants = [p%constants, found]
                end if
            end select
            if (.not. r%ok) exit
        end do
        ok = r%ok
        message = r%message
    end subroutine parse_program

    subroutine fail(r, text)
        type(reader_t), intent(inout) :: r
        character(*), intent(in) :: text
        character(16) :: number

        if (.not. r%ok) return
        r%ok = .false.
        number = ''
        if (r%at >= 1 .and. r%at <= r%n_lines) write (number, '(i0)') r%lines(r%at)%number
        r%message = 'kernel program, line '//trim(number)//': '//text
        if (r%at >= 1 .and. r%at <= r%n_lines) &
            r%message = r%message//' in "'//r%lines(r%at)%text//'"'
    end subroutine fail

    ! ------------------------------------------------------------ lines and tokens --

    !> Statements of the source: comments removed, continuations joined, lower case.
    subroutine split_lines(source, r)
        character(*), intent(in) :: source
        type(reader_t), intent(inout) :: r
        character(:), allocatable :: line, pending
        integer :: first, last, number, start, k, code
        type(line_t), allocatable :: grown(:)

        allocate (r%lines(256))
        first = 1
        number = 0
        start = 0
        pending = ''
        do while (first <= len(source))
            last = index(source(first:), new_line('a'))
            if (last == 0) last = len(source) - first + 2
            line = source(first:first + last - 2)
            first = first + last
            number = number + 1
            k = index(line, '!')
            if (k > 0) line = line(:k - 1)
            do k = 1, len(line)
                code = iachar(line(k:k))
                if (code >= 65 .and. code <= 90) line(k:k) = achar(code + 32)
            end do
            line = trim(adjustl(line))
            if (len(line) == 0) cycle
            if (line(1:1) == '&') line = trim(adjustl(line(2:)))
            if (len(pending) == 0) start = number
            if (line(len(line):) == '&') then
                pending = pending//line(:len(line) - 1)
                cycle
            end if
            pending = pending//line
            if (r%n_lines == size(r%lines)) then
                allocate (grown(2*r%n_lines))
                grown(:r%n_lines) = r%lines
                call move_alloc(grown, r%lines)
            end if
            r%n_lines = r%n_lines + 1
            r%lines(r%n_lines)%text = pending
            r%lines(r%n_lines)%number = start
            pending = ''
        end do
    end subroutine split_lines

    logical function next_line(r)
        type(reader_t), intent(inout) :: r

        next_line = .false.
        if (.not. r%ok) return
        if (r%at >= r%n_lines) return
        r%at = r%at + 1
        call tokenize(r)
        next_line = r%ok
    end function next_line

    subroutine tokenize(r)
        type(reader_t), intent(inout) :: r
        character(:), allocatable :: s
        integer :: i, j, n

        s = r%lines(r%at)%text
        if (allocated(r%tokens)) deallocate (r%tokens)
        allocate (r%tokens(len(s) + 1))
        r%n_tokens = 0
        r%pos = 1
        i = 1
        n = len(s)
        do while (i <= n)
            if (s(i:i) == ' ') then
                i = i + 1
                cycle
            end if
            r%n_tokens = r%n_tokens + 1
            if (is_letter(s(i:i))) then
                j = i
                do while (j < n)
                    if (.not. (is_letter(s(j + 1:j + 1)) .or. is_digit(s(j + 1:j + 1)))) exit
                    j = j + 1
                end do
                r%tokens(r%n_tokens)%what = T_NAME
            else if (is_digit(s(i:i)) .or. starts_fraction(s, i)) then
                j = number_end(s, i)
                r%tokens(r%n_tokens)%what = T_NUMBER
            else
                j = operator_end(s, i)
                if (j < i) then
                    call fail(r, 'unexpected character "'//s(i:i)//'"')
                    return
                end if
                r%tokens(r%n_tokens)%what = T_OP
            end if
            r%tokens(r%n_tokens)%text = s(i:j)
            i = j + 1
        end do
    end subroutine tokenize

    pure logical function is_letter(c)
        character, intent(in) :: c

        is_letter = (c >= 'a' .and. c <= 'z') .or. c == '_'
    end function is_letter

    pure logical function is_digit(c)
        character, intent(in) :: c

        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    pure logical function starts_fraction(s, i)
        character(*), intent(in) :: s
        integer, intent(in) :: i

        starts_fraction = .false.
        if (s(i:i) == '.' .and. i < len(s)) starts_fraction = is_digit(s(i + 1:i + 1))
    end function starts_fraction

    !> End of the number at i, with its exponent and kind.
    pure integer function number_end(s, i) result(j)
        character(*), intent(in) :: s
        integer, intent(in) :: i
        integer :: k

        j = i - 1
        call pass_digits(s, j)
        if (j < len(s)) then
            ! "1.and." is no number with a fraction.
            if (s(j + 1:j + 1) == '.' .and. .not. dotted_word(s, j + 1)) then
                j = j + 1
                call pass_digits(s, j)
            end if
        end if
        if (j < len(s)) then
            if (s(j + 1:j + 1) == 'e' .or. s(j + 1:j + 1) == 'd') then
                k = j + 2
                if (k <= len(s)) then
                    if (s(k:k) == '+' .or. s(k:k) == '-') k = k + 1
                end if
                if (k <= len(s)) then
                    if (is_digit(s(k:k))) then
                        j = k
                        call pass_digits(s, j)
                    end if
                end if
            end if
        end if
        if (j < len(s)) then
            if (s(j + 1:j + 1) == '_') then
                j = j + 1
                do while (j < len(s))
                    if (.not. (is_letter(s(j + 1:j + 1)) .or. is_digit(s(j + 1:j + 1)))) exit
                    j = j + 1
                end do
            end if
        end if

    end function number_end

    pure subroutine pass_digits(s, j)
        character(*), intent(in) :: s
        integer, intent(inout) :: j

        do while (j < len(s))
            if (.not. is_digit(s(j + 1:j + 1))) exit
            j = j + 1
        end do
    end subroutine pass_digits

    !> Whether an operator or constant in dots starts at i.
    pure logical function dotted_word(s, i)
        character(*), intent(in) :: s
        integer, intent(in) :: i

        dotted_word = .false.
        if (i + 2 > len(s)) return
        dotted_word = is_letter(s(i + 1:i + 1)) .and. is_letter(s(i + 2:i + 2))
    end function dotted_word

    pure integer function operator_end(s, i) result(j)
        character(*), intent(in) :: s
        integer, intent(in) :: i
        character(2) :: two

        two = s(i:min(len(s), i + 1))
        j = i
        select case (two)
        case ('==', '/=', '<=', '>=', '**', '::', '//')
            j = i + 1
            return
        end select
        if (s(i:i) == '.') then
            j = index(s(i + 1:), '.')
            if (j > 0) j = i + j
            return
        end if
        if (index('+-*/()=<>,:%[]', s(i:i)) == 0) j = i - 1
    end function operator_end

    function token(r, i) result(text)
        type(reader_t), intent(in) :: r
        integer, intent(in) :: i
        character(:), allocatable :: text

        text = ''
        if (i >= 1 .and. i <= r%n_tokens) text = r%tokens(i)%text
    end function token

    !> Whether the next token is `text`, which is then taken.
    logical function take(r, text)
        type(reader_t), intent(inout) :: r
        character(*), intent(in) :: text

        take = .false.
        if (r%pos > r%n_tokens) return
        take = r%tokens(r%pos)%text == text
        if (take) r%pos = r%pos + 1
    end function take

    subroutine expect(r, text)
        type(reader_t), intent(inout) :: r
        character(*), intent(in) :: text

        if (.not. take(r, text)) call fail(r, 'expected "'//text//'"')
    end subroutine expect

    subroutine expect_end(r)
        type(reader_t), intent(inout) :: r

        if (r%ok .and. r%pos <= r%n_tokens) call fail(r, 'unexpected text')
    end subroutine expect_end

    function name_here(r) result(text)
        type(reader_t), intent(inout) :: r
        character(:), allocatable :: text

        text = token(r, r%pos)
        if (r%pos > r%n_tokens) then
            call fail(r, 'expected a name')
        else if (r%tokens(r%pos)%what /= T_NAME) then
            call fail(r, 'expected a name')
        end if
        r%pos = r%pos + 1
    end function name_here

    integer function add_node(r, p, what, name, a, b, c) result(id)
        type(reader_t), intent(in) :: r
        type(program_t), intent(inout) :: p
        integer, intent(in) :: what
        character(*), intent(in) :: name
        integer, intent(in), optional :: a, b, c
        type(node_t), allocatable :: grown(:)

        if (p%n == size(p%nodes)) then
            allocate (grown(2*p%n))
            grown(:p%n) = p%nodes
            call move_alloc(grown, p%nodes)
        end if
        p%n = p%n + 1
        id = p%n
        p%nodes(id)%what = what
        p%nodes(id)%name = name
        p%nodes(id)%kind = ''
        p%nodes(id)%line = r%lines(r%at)%number
        if (present(a)) p%nodes(id)%a = a
        if (present(b)) p%nodes(id)%b = b
        if (present(c)) p%nodes(id)%c = c
    end function add_node

    ! ----------------------------------------------------------------- expressions --

    recursive integer function expression(r, p, level) result(id)
        !! Level 1 .or., 2 .and., 3 .not., 4 comparison, 5 sum, 6 product, 7 power.
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        integer, intent(in) :: level
        character(:), allocatable :: op
        integer :: right

        id = 0
        if (.not. r%ok) return
        if (level == 3) then
            if (take(r, '.not.')) then
                right = expression(r, p, 3)
                id = add_node(r, p, N_UNARY, '.not.', right)
                return
            end if
        else if (level == 5) then
            if (take(r, '-')) then
                right = expression(r, p, 6)
                id = add_node(r, p, N_UNARY, '-', right)
            else if (take(r, '+')) then
                id = expression(r, p, 6)
            end if
        else if (level == 7) then
            id = primary(r, p)
            if (take(r, '**')) then
                if (take(r, '-')) then
                    call fail(r, 'powers take a positive integer')
                    return
                end if
                right = expression(r, p, 7)
                id = add_node(r, p, N_BINARY, '**', id, right)
            end if
            return
        end if
        if (id == 0) id = expression(r, p, level + 1)
        do while (r%ok)
            op = token(r, r%pos)
            if (.not. belongs(op, level)) exit
            r%pos = r%pos + 1
            right = expression(r, p, level + 1)
            id = add_node(r, p, N_BINARY, op, id, right)
            if (level == 4) exit
        end do
    end function expression

    pure logical function belongs(op, level)
        character(*), intent(in) :: op
        integer, intent(in) :: level

        belongs = .false.
        select case (level)
        case (1)
            belongs = op == '.or.' .or. op == '.eqv.' .or. op == '.neqv.'
        case (2)
            belongs = op == '.and.'
        case (4)
            belongs = op == '<' .or. op == '<=' .or. op == '>' .or. op == '>=' .or. &
                op == '==' .or. op == '/='
        case (5)
            belongs = op == '+' .or. op == '-'
        case (6)
            belongs = op == '*' .or. op == '/'
        end select
    end function belongs

    recursive integer function primary(r, p) result(id)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        character(:), allocatable :: text
        integer :: k, args, status

        id = 0
        if (.not. r%ok) return
        if (r%pos > r%n_tokens) then
            call fail(r, 'expression ends early')
            return
        end if
        text = token(r, r%pos)
        select case (r%tokens(r%pos)%what)
        case (T_NUMBER)
            r%pos = r%pos + 1
            k = index(text, '_')
            if (k == 0) k = len(text) + 1
            if (verify(text(:k - 1), '0123456789') == 0) then
                id = add_node(r, p, N_INT, text(:k - 1))
                read (text(:k - 1), *, iostat=status) p%nodes(id)%ival
                if (status /= 0) call fail(r, 'integer out of range')
            else
                id = add_node(r, p, N_REAL, text(:k - 1))
            end if
            p%nodes(id)%kind = text(k + 1:)
        case (T_NAME)
            r%pos = r%pos + 1
            id = add_node(r, p, N_NAME, text)
            do while (r%ok)
                if (take(r, '(')) then
                    args = list(r, p, ')')
                    id = add_node(r, p, N_REF, '', id, args)
                else if (take(r, '%')) then
                    text = name_here(r)
                    id = add_node(r, p, N_MEMBER, text, id)
                else
                    exit
                end if
            end do
        case default
            if (take(r, '(')) then
                id = expression(r, p, 1)
                call expect(r, ')')
            else if (take(r, '[')) then
                args = list(r, p, ']')
                id = add_node(r, p, N_ARRAY, '', args)
            else if (take(r, '.true.')) then
                id = add_node(r, p, N_LOGICAL, 'true')
                p%nodes(id)%ival = 1
            else if (take(r, '.false.')) then
                id = add_node(r, p, N_LOGICAL, 'false')
            else
                call fail(r, 'unexpected "'//text//'"')
            end if
        end select
    end function primary

    !> Expressions, keyword arguments and ranges up to `close`. Returns the first.
    recursive integer function list(r, p, close) result(head)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        character(*), intent(in) :: close
        character(:), allocatable :: name
        integer :: id, last, upper

        head = 0
        last = 0
        if (take(r, close)) return
        do while (r%ok)
            if (token(r, r%pos + 1) == '=') then
                name = name_here(r)
                r%pos = r%pos + 1
                id = expression(r, p, 1)
                id = add_node(r, p, N_KEYWORD, name, id)
            else
                id = 0
                if (token(r, r%pos) /= ':') id = expression(r, p, 1)
                if (take(r, ':')) then
                    upper = 0
                    if (token(r, r%pos) /= ',' .and. token(r, r%pos) /= close) &
                        upper = expression(r, p, 1)
                    id = add_node(r, p, N_RANGE, '', id, upper)
                end if
            end if
            if (.not. r%ok) return
            if (last == 0) then
                head = id
            else
                p%nodes(last)%next = id
            end if
            last = id
            if (take(r, close)) return
            call expect(r, ',')
        end do
    end function list

    ! ---------------------------------------------------------------- declarations --

    subroutine read_declaration(r, p, found)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        type(decl_t), allocatable, intent(out) :: found(:)
        type(decl_t) :: d, one
        character(:), allocatable :: word
        integer :: shape

        allocate (found(0))
        d%base = name_here(r)
        d%kind = ''
        d%intent = ''
        d%line = r%lines(r%at)%number
        select case (d%base)
        case ('real', 'integer', 'logical')
            if (take(r, '(')) then
                if (token(r, r%pos + 1) == '=') r%pos = r%pos + 2
                d%kind = name_here(r)
                call expect(r, ')')
            end if
        case ('type')
            call expect(r, '(')
            d%base = name_here(r)
            call expect(r, ')')
        case default
            call fail(r, 'unknown statement')
            return
        end select
        shape = 0
        do while (take(r, ','))
            word = name_here(r)
            select case (word)
            case ('parameter')
                d%parameter = .true.
            case ('intent')
                call expect(r, '(')
                d%intent = name_here(r)
                call expect(r, ')')
            case ('dimension')
                call expect(r, '(')
                shape = list(r, p, ')')
            case ('pointer')
                d%table = .true.
            case ('value', 'contiguous')
            case default
                call fail(r, 'unknown attribute "'//word//'"')
                return
            end select
        end do
        call expect(r, '::')
        do while (r%ok)
            one = d
            one%name = name_here(r)
            one%shape = shape
            if (take(r, '(')) one%shape = list(r, p, ')')
            if (take(r, '=')) then
                one%init = expression(r, p, 1)
            else if (d%parameter) then
                call fail(r, 'a parameter needs a value')
            end if
            found = [found, one]
            if (.not. take(r, ',')) exit
        end do
        call expect_end(r)
    end subroutine read_declaration

    subroutine read_type(r, p)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        type(type_t) :: t
        type(decl_t), allocatable :: found(:)

        r%pos = 2
        do while (r%pos <= r%n_tokens)
            t%name = token(r, r%pos)
            r%pos = r%pos + 1
        end do
        allocate (t%members(0))
        do while (next_line(r))
            if (token(r, 1) == 'end') exit
            call read_declaration(r, p, found)
            t%members = [t%members, found]
        end do
        p%types = [p%types, t]
    end subroutine read_type

    ! ------------------------------------------------------------------ procedures --

    subroutine read_procedure(r, p)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        type(procedure_t) :: f
        type(decl_t), allocatable :: found(:)
        character(:), allocatable :: word
        integer :: last

        do
            word = name_here(r)
            if (word /= 'pure' .and. word /= 'elemental') exit
        end do
        if (word /= 'subroutine' .and. word /= 'function') then
            call fail(r, 'expected a subroutine or function')
            return
        end if
        f%function = word == 'function'
        f%name = name_here(r)
        f%result = ''
        if (f%function) f%result = f%name
        allocate (f%args(0), f%decls(0))
        if (take(r, '(')) then
            do while (r%ok .and. .not. take(r, ')'))
                f%args = [f%args, str(name_here(r))]
                if (token(r, r%pos) == ',') r%pos = r%pos + 1
            end do
        end if
        if (take(r, 'result')) then
            call expect(r, '(')
            f%result = name_here(r)
            call expect(r, ')')
        end if
        last = 0
        do while (next_line(r))
            if (token(r, 1) == 'end' .and. (r%n_tokens == 1 .or. &
                token(r, 2) == word)) exit
            if (is_declaration(r)) then
                call read_declaration(r, p, found)
                f%decls = [f%decls, found]
            else
                call append(p, f%body, last, statement(r, p))
            end if
        end do
        p%procedures = [p%procedures, f]
    end subroutine read_procedure

    logical function is_declaration(r)
        type(reader_t), intent(in) :: r
        integer :: k

        is_declaration = .false.
        do k = 1, r%n_tokens
            if (r%tokens(k)%text == '::') is_declaration = .true.
        end do
    end function is_declaration

    subroutine append(p, head, last, id)
        type(program_t), intent(inout) :: p
        integer, intent(inout) :: head, last
        integer, intent(in) :: id

        if (id == 0) return
        if (last == 0) then
            head = id
        else
            p%nodes(last)%next = id
        end if
        last = id
    end subroutine append

    !> The statement on the current line, with its block if it opens one.
    recursive integer function statement(r, p) result(id)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        character(:), allocatable :: word, name
        integer :: cond, body, lo, hi

        id = 0
        word = token(r, 1)
        if (token(r, 2) == '=' .or. token(r, 2) == '%') word = ''
        select case (word)
        case ('if')
            r%pos = 2
            call expect(r, '(')
            cond = expression(r, p, 1)
            call expect(r, ')')
            if (.not. r%ok) return
            if (token(r, r%pos) == 'then' .and. r%pos == r%n_tokens) then
                id = if_block(r, p, cond)
            else
                body = simple(r, p)
                id = add_node(r, p, N_IF, '', cond, body)
            end if
        case ('do')
            r%pos = 2
            if (take(r, 'while')) then
                call expect(r, '(')
                cond = expression(r, p, 1)
                call expect(r, ')')
                call expect_end(r)
                id = add_node(r, p, N_WHILE, '', cond)
                body = block(r, p)
                p%nodes(id)%c = body
            else
                name = name_here(r)
                call expect(r, '=')
                lo = expression(r, p, 1)
                call expect(r, ',')
                hi = expression(r, p, 1)
                if (token(r, r%pos) == ',') call fail(r, 'loops have the stride 1')
                call expect_end(r)
                id = add_node(r, p, N_DO, name, lo, hi)
                body = block(r, p)
                p%nodes(id)%c = body
            end if
        case default
            id = simple(r, p)
        end select
    end function statement

    !> Assignment, call or exit.
    recursive integer function simple(r, p) result(id)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        character(:), allocatable :: name
        integer :: left, right

        id = 0
        if (token(r, r%pos) == 'exit' .and. r%pos == r%n_tokens) then
            r%pos = r%pos + 1
            id = add_node(r, p, N_EXIT, '')
        else if (token(r, r%pos) == 'call') then
            r%pos = r%pos + 1
            name = name_here(r)
            right = 0
            if (take(r, '(')) right = list(r, p, ')')
            id = add_node(r, p, N_CALL, name, right)
        else
            left = primary(r, p)
            call expect(r, '=')
            right = expression(r, p, 1)
            id = add_node(r, p, N_ASSIGN, '', left, right)
        end if
        call expect_end(r)
    end function simple

    recursive integer function if_block(r, p, cond) result(id)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        integer, intent(in) :: cond
        integer :: body, other

        id = add_node(r, p, N_IF, '', cond)
        body = block(r, p)
        p%nodes(id)%b = body
        if (.not. r%ok .or. token(r, 1) == 'end') return
        if (token(r, 2) == 'if') then
            r%pos = 3
            call expect(r, '(')
            other = expression(r, p, 1)
            call expect(r, ')')
            other = if_block(r, p, other)
        else
            other = block(r, p)
        end if
        p%nodes(id)%c = other
    end function if_block

    !> Statements up to the line that ends the block, `end` or `else`, which stays current.
    recursive integer function block(r, p) result(head)
        type(reader_t), intent(inout) :: r
        type(program_t), intent(inout) :: p
        integer :: last

        head = 0
        last = 0
        do while (next_line(r))
            if ((token(r, 1) == 'end' .or. token(r, 1) == 'else') .and. &
                token(r, 2) /= '=') return
            call append(p, head, last, statement(r, p))
        end do
        call fail(r, 'block without end')
    end function block

end module fortgen_program_parse

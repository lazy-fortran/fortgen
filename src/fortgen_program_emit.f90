module fortgen_program_emit
    !! Source of a flattened kernel program: Fortran over a block of lanes for the vector
    !! registers of a CPU, and C++ for one thread of CUDA or Metal.
    !!
    !! On the CPU every scalar that differs between the lanes is computed in loops over
    !! the lanes. A branch assigns under a mask, and is skipped where no lane takes it if
    !! it is long. A loop runs until every lane has left it. Lanes do not affect each
    !! other. Conditions are integers with all bits set or clear, because compilers turn
    !! a merge under a logical into branches that they fail to vectorise. On a device the
    !! branches and loops are those of the program.
    use, intrinsic :: iso_fortran_env, only: int64, real32, real64
    use fortgen_string, only: str_t, str, chars, shortest_decimal
    use fortgen_buffer, only: buffer_t
    use fortgen_layout, only: wrap_fortran_source, wrap_c_source
    use fortgen_program_parse, only: program_t, decl_t, N_INT
    use fortgen_program_ir
    use fortgen_program_optimize, only: optimize_program
    implicit none
    private

    public :: emit_program_lanes, emit_lanes_support, emit_program_device
    public :: emit_type_fortran, emit_type_lanes, emit_type_device, emit_device_prelude

    integer, parameter :: FORTRAN = 0, DEVICE = 1

    !> Operations above which a branch is skipped if no lane takes it.
    integer, parameter :: LONG_BRANCH = 60

    !> A loop over the lanes with the scalar statements ahead of it. Variables stand as
    !> #number; in the text until all their uses are known.
    type :: segment_t
        type(buffer_t) :: ahead, body
        integer :: indent = 0
    end type segment_t

    type :: writer_t
        type(flat_t) :: f
        integer :: dialect = FORTRAN
        type(segment_t), allocatable :: segments(:)
        integer :: n = 0
        !> Segment of a variable, or -1 for several.
        integer, allocatable :: segment_of(:)
        integer :: indent = 2
        !> The procedure of the program that the last comment names.
        integer :: shown = 0
    end type writer_t

contains

    function number(i) result(text)
        integer, intent(in) :: i
        character(:), allocatable :: text

        text = chars(str(i))
    end function number

    !> The name of the procedure of the program that the next statements of a block come
    !> from, if it is not the one shown last and more than two follow. Empty otherwise.
    function origin_text(f, block, i, shown) result(text)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: block, i
        integer, intent(inout) :: shown
        character(:), allocatable :: text
        integer, parameter :: FEW = 2
        integer :: k

        text = ''
        associate (list => f%block(block)%stmts(:f%block(block)%n))
            do k = i, i + FEW
                if (k > size(list)) return
                if (f%stmt(list(k))%what /= S_SET) return
                if (f%stmt(list(k))%origin /= f%stmt(list(i))%origin) return
            end do
            if (f%stmt(list(i))%origin == shown) return
            shown = f%stmt(list(i))%origin
        end associate
        if (shown > 0) text = chars(f%source(shown))
    end function origin_text

    ! ----------------------------------------------------------------- expressions --

    recursive subroutine put_expr(w, b, e, mask, level)
        !! Text that needs no parentheses beside an operator that binds as `level`: 0 for
        !! none, ADDS and FACTOR for + and *, ATOM for the right of * and /. An index is
        !! safe in the lanes outside of `mask`.
        type(writer_t), intent(in) :: w
        type(buffer_t), intent(inout) :: b
        integer, intent(in) :: e
        character(*), intent(in) :: mask
        integer, intent(in), optional :: level
        integer, parameter :: ADDS = 1, FACTOR = 2, ATOM = 3
        logical :: fortran_text, closed
        integer :: around

        around = 0
        if (present(level)) around = level
        fortran_text = w%dialect == FORTRAN
        associate (x => w%f%expr(e))
            select case (x%op)
            case (OP_VAR)
                call b%put('#'//number(x%var)//';')
            case (OP_REAL)
                closed = around > 0 .and. x%rval < 0.0_real64
                if (closed) call b%put('(')
                call b%put(real_text(w, x%rval, x%ty))
                if (closed) call b%put(')')
            case (OP_INT)
                closed = around > 0 .and. x%ival < 0
                if (closed) call b%put('(')
                call b%put(int_text(w, x%ival, x%ty))
                if (closed) call b%put(')')
            case (OP_BOOL)
                if (fortran_text) then
                    call b%put(trim(merge('-1', '0 ', x%ival /= 0)))
                else
                    call b%put(trim(merge('true ', 'false', x%ival /= 0)))
                end if
            case (OP_ADD, OP_SUB, OP_MUL)
                if (x%ty == TY_I8 .and. .not. fortran_text) then
                    ! Signed overflow has no value in C++.
                    call b%put('(FG_LONG)((FG_ULONG)')
                    call put_expr(w, b, x%a, mask, ATOM)
                    call b%put(' '//operator_text(x%op, fortran_text)//' (FG_ULONG)')
                    call put_expr(w, b, x%b, mask, ATOM)
                    call b%put(')')
                else if (x%op == OP_MUL) then
                    call infix(FACTOR, FACTOR, ATOM)
                else
                    call infix(ADDS, ADDS, FACTOR)
                end if
            case (OP_DIV)
                call infix(FACTOR, FACTOR, ATOM)
            case (OP_AND, OP_OR)
                if (fortran_text) then
                    call call_text(trim(merge('iand', 'ior ', x%op == OP_AND)))
                else
                    call infix(0, beside(x%op, x%a), beside(x%op, x%b))
                end if
            case (OP_LT, OP_LE, OP_GT, OP_GE, OP_EQ, OP_NE)
                if (.not. fortran_text) then
                    call infix(0, ADDS, ADDS)
                else if (w%f%expr(x%a)%ty == TY_BOOL) then
                    if (x%op == OP_EQ) call b%put('not(')
                    call call_text('ieor')
                    if (x%op == OP_EQ) call b%put(')')
                else
                    call b%put('merge(-1, 0, ')
                    around = 0
                    call infix(0, ADDS, ADDS)
                    call b%put(')')
                end if
            case (OP_NEG)
                closed = around > ADDS
                if (closed) call b%put('(')
                call b%put('-')
                call put_expr(w, b, x%a, mask, FACTOR)
                if (closed) call b%put(')')
            case (OP_NOT)
                if (fortran_text) then
                    call call_text('not')
                else
                    call b%put('!')
                    call put_expr(w, b, x%a, mask, ATOM)
                end if
            case (OP_SELECT)
                if (fortran_text) then
                    call b%put('pick(')
                    call put_expr(w, b, x%b, mask)
                    call b%put(', ')
                    call put_expr(w, b, x%c, mask)
                    call b%put(', ')
                    call put_expr(w, b, x%a, mask)
                    call b%put(')')
                else
                    if (around > 0) call b%put('(')
                    call put_expr(w, b, x%a, mask, ADDS)
                    call b%put(' ? ')
                    call put_expr(w, b, x%b, mask, ADDS)
                    call b%put(' : ')
                    call put_expr(w, b, x%c, mask, ADDS)
                    if (around > 0) call b%put(')')
                end if
            case (OP_FLOOR)
                if (fortran_text) then
                    ! aint has a vector instruction where floor has none.
                    call b%put('(aint(')
                    call put_expr(w, b, x%a, mask)
                    call b%put(') - merge('//real_text(w, 1.0_real64, x%ty)//', '// &
                        real_text(w, 0.0_real64, x%ty)//', ')
                    call put_expr(w, b, x%a, mask, ADDS)
                    call b%put(' < aint(')
                    call put_expr(w, b, x%a, mask)
                    call b%put(')))')
                else
                    call call_text('floor')
                end if
            case (OP_AINT)
                call call_text(trim(merge('aint ', 'trunc', fortran_text)))
            case (OP_ABS)
                call call_text(trim(merge('abs ', 'fabs', fortran_text)))
            case (OP_SQRT)
                call call_text('sqrt')
            case (OP_MIN, OP_MAX)
                if (fortran_text .or. .not. is_real(x%ty)) then
                    call call_text(merge('min', 'max', x%op == OP_MIN))
                else
                    call call_text(merge('fmin', 'fmax', x%op == OP_MIN))
                end if
            case (OP_CAST)
                call cast_text()
            case (OP_LOAD)
                call load_text()
            case (OP_SAFE)
                if (len(mask) > 0) then
                    call b%put('pick(')
                    call put_expr(w, b, x%a, mask)
                    call b%put(', '//int_text(w, x%ival, x%ty)//', '//mask//')')
                else
                    call put_expr(w, b, x%a, mask, around)
                end if
            case (OP_IAND, OP_IOR, OP_IEOR)
                if (fortran_text) then
                    if (x%op == OP_IAND) call call_text('iand')
                    if (x%op == OP_IOR) call call_text('ior')
                    if (x%op == OP_IEOR) call call_text('ieor')
                else
                    call infix(0, ATOM, ATOM)
                end if
            case (OP_SHIFTL, OP_SHIFTR)
                if (fortran_text) then
                    call call_text(merge('shiftl', 'shiftr', x%op == OP_SHIFTL))
                else
                    call b%put('('//type_text(w, x%ty)//')(('//unsigned_text(x%ty)//')')
                    call put_expr(w, b, x%a, mask, ATOM)
                    call b%put(merge(' << ', ' >> ', x%op == OP_SHIFTL))
                    call put_expr(w, b, x%b, mask, ATOM)
                    call b%put(')')
                end if
            case (OP_BITS, OP_FROM_BITS)
                if (fortran_text) then
                    call b%put('transfer(')
                    call put_expr(w, b, x%a, mask)
                    call b%put(', '//merge('0_int32', '0.0_sp ', x%op == OP_BITS)//')')
                else
                    call call_text(trim(merge('fg_bits     ', 'fg_from_bits', &
                        x%op == OP_BITS)))
                end if
            end select
        end associate

    contains

        !> An operator that binds as `mine`, between text for `left` and `right`.
        recursive subroutine infix(mine, left, right)
            integer, intent(in) :: mine, left, right
            logical :: closed

            closed = around > mine
            if (closed) call b%put('(')
            call put_expr(w, b, w%f%expr(e)%a, mask, left)
            associate (x => w%f%expr(e), y => w%f%expr(w%f%expr(e)%b))
                if (x%op == OP_ADD .and. y%op == OP_INT .and. y%ival < 0) then
                    call b%put(' - '//int_text(w, -y%ival, y%ty))
                else
                    call b%put(' '//operator_text(x%op, fortran_text)//' ')
                    call put_expr(w, b, x%b, mask, right)
                end if
            end associate
            if (closed) call b%put(')')
        end subroutine infix

        !> Comparisons need no parentheses beside && and ||, nor does the same operator.
        integer function beside(op, kid)
            integer, intent(in) :: op, kid

            beside = merge(0, ADDS, w%f%expr(kid)%op == op .or. &
                (w%f%expr(kid)%op >= OP_LT .and. w%f%expr(kid)%op <= OP_NE))
        end function beside

        recursive subroutine call_text(name)
            character(*), intent(in) :: name

            call b%put(name//'(')
            if (fortran_text .and. (name == 'min' .or. name == 'max')) then
                call list_text(e, w%f%expr(e)%op)
                call b%put(')')
                return
            end if
            call put_expr(w, b, w%f%expr(e)%a, mask)
            if (w%f%expr(e)%b > 0) then
                call b%put(', ')
                call put_expr(w, b, w%f%expr(e)%b, mask)
            end if
            call b%put(')')
        end subroutine call_text

        !> The operands of nested calls of the same function.
        recursive subroutine list_text(id, op)
            integer, intent(in) :: id, op

            if (w%f%expr(id)%op /= op) then
                call put_expr(w, b, id, mask)
                return
            end if
            call list_text(w%f%expr(id)%a, op)
            call b%put(', ')
            call list_text(w%f%expr(id)%b, op)
        end subroutine list_text

        recursive subroutine cast_text()
            if (.not. fortran_text) then
                call b%put('('//type_text(w, w%f%expr(e)%ty)//')')
                call put_expr(w, b, w%f%expr(e)%a, mask, ATOM)
                return
            end if
            call b%put(trim(merge('real(', 'int( ', is_real(w%f%expr(e)%ty))))
            call put_expr(w, b, w%f%expr(e)%a, mask)
            call b%put(', '//kind_text(w%f%expr(e)%ty)//')')
        end subroutine cast_text

        recursive subroutine load_text()
            type(expr_t) :: index
            integer(int64) :: shift

            call b%put('#'//number(w%f%expr(e)%var)//';')
            if (fortran_text) then
                call b%put('(')
                call put_expr(w, b, w%f%expr(e)%a, mask)
                call b%put(')')
                return
            end if
            ! Positions count from one in the program.
            index = w%f%expr(w%f%expr(e)%a)
            call b%put('[')
            if (index%op == OP_INT) then
                call b%put(chars(str(index%ival - 1)))
            else
                shift = -1
                if (index%op == OP_ADD) then
                    if (w%f%expr(index%b)%op == OP_INT) then
                        shift = shift + w%f%expr(index%b)%ival
                        call put_expr(w, b, index%a, mask, ADDS)
                    else
                        call put_expr(w, b, w%f%expr(e)%a, mask, ADDS)
                    end if
                else
                    call put_expr(w, b, w%f%expr(e)%a, mask, ADDS)
                end if
                if (shift < 0) call b%put(' - '//chars(str(-shift)))
                if (shift > 0) call b%put(' + '//chars(str(shift)))
            end if
            call b%put(']')
        end subroutine load_text

    end subroutine put_expr

    pure function operator_text(op, fortran_text) result(text)
        integer, intent(in) :: op
        logical, intent(in) :: fortran_text
        character(:), allocatable :: text

        select case (op)
        case (OP_ADD); text = '+'
        case (OP_SUB); text = '-'
        case (OP_MUL); text = '*'
        case (OP_DIV); text = '/'
        case (OP_LT); text = '<'
        case (OP_LE); text = '<='
        case (OP_GT); text = '>'
        case (OP_GE); text = '>='
        case (OP_EQ); text = '=='
        case (OP_NE); text = trim(merge('/=', '!=', fortran_text))
        case (OP_AND); text = trim(merge('.and.', '&&   ', fortran_text))
        case (OP_OR); text = trim(merge('.or.', '||  ', fortran_text))
        case (OP_IAND); text = '&'
        case (OP_IOR); text = '|'
        case default; text = '^'
        end select
    end function operator_text

    function real_text(w, value, ty) result(text)
        type(writer_t), intent(in) :: w
        real(real64), intent(in) :: value
        integer, intent(in) :: ty
        character(:), allocatable :: text
        real(real32) :: high

        if (ty == TY_SP) then
            text = single_text(value)
        else
            text = shortest_decimal(value, .false.)
        end if
        if (w%dialect == FORTRAN) then
            text = text//trim(merge('_sp', '_dp', ty == TY_SP))
        else if (ty == TY_SP) then
            text = text//'f'
        else
            ! The nearest double, and the nearest sum of two floats for Metal.
            high = real(value, real32)
            text = 'FG_DP('//text//', '//single_text(real(high, real64))//'f, '// &
                single_text(value - real(high, real64))//'f)'
        end if
    end function real_text

    !> The shortest decimal that is read as the single precision number `value`.
    function single_text(value) result(text)
        real(real64), intent(in) :: value
        character(:), allocatable :: text
        character(24) :: line
        character(12) :: form
        real(real64) :: short
        real(real32) :: back
        integer :: digits

        do digits = 0, 8
            write (form, '(a,i0,a)') '(es24.', digits, 'e3)'
            write (line, form) value
            read (line, *) back
            if (back == real(value, real32)) exit
        end do
        read (line, *) short
        text = shortest_decimal(short, .false.)
    end function single_text

    function int_text(w, value, ty) result(text)
        type(writer_t), intent(in) :: w
        integer(int64), intent(in) :: value
        integer, intent(in) :: ty
        character(:), allocatable :: text
        character(16) :: hex

        if (value == -huge(value) - 1) then
            write (hex, '(z16.16)') value
            text = trim(merge("int(z'       ", '(FG_LONG)0x  ', w%dialect == FORTRAN))//hex
            text = text//trim(merge("', i8)", 'ull   ', w%dialect == FORTRAN))
            return
        end if
        text = chars(str(value))
        if (ty == TY_I8) then
            if (w%dialect == FORTRAN) then
                text = text//'_i8'
            else
                text = '(FG_LONG)'//text//'l'
            end if
        end if
    end function int_text

    pure function kind_text(ty) result(text)
        integer, intent(in) :: ty
        character(:), allocatable :: text

        select case (ty)
        case (TY_SP); text = 'sp'
        case (TY_DP); text = 'dp'
        case (TY_I8); text = 'i8'
        case default; text = 'int32'
        end select
    end function kind_text

    pure function unsigned_text(ty) result(text)
        integer, intent(in) :: ty
        character(:), allocatable :: text

        text = trim(merge('FG_ULONG', 'unsigned', ty == TY_I8))
    end function unsigned_text

    pure function type_text(w, ty) result(text)
        type(writer_t), intent(in) :: w
        integer, intent(in) :: ty
        character(:), allocatable :: text

        if (w%dialect == FORTRAN) then
            select case (ty)
            case (TY_BOOL); text = 'integer(int32)'
            case (TY_SP, TY_DP); text = 'real('//kind_text(ty)//')'
            case default; text = 'integer('//kind_text(ty)//')'
            end select
            return
        end if
        select case (ty)
        case (TY_SP); text = 'float'
        case (TY_DP); text = 'fg_double'
        case (TY_I4); text = 'int'
        case (TY_I8); text = 'FG_LONG'
        case default; text = 'bool'
        end select
    end function type_text

    !> `text` with each #number; replaced. In a loop over the lanes a variable of several
    !> segments is an element of its array.
    function resolved(w, text, in_loop) result(source)
        type(writer_t), intent(in) :: w
        character(*), intent(in) :: text
        logical, intent(in) :: in_loop
        character(:), allocatable :: source
        type(buffer_t) :: b
        integer :: at, mark, last, var

        at = 1
        do
            mark = index(text(at:), '#')
            if (mark == 0) exit
            call b%put(text(at:at + mark - 2))
            last = at + mark - 1 + index(text(at + mark:), ';')
            read (text(at + mark:last - 1), *) var
            call b%put(variable_text(w, var, in_loop))
            at = last + 1
        end do
        call b%put(text(at:))
        source = b%str()
    end function resolved

    function variable_text(w, var, in_loop) result(text)
        type(writer_t), intent(in) :: w
        integer, intent(in) :: var
        logical, intent(in) :: in_loop
        character(:), allocatable :: text
        integer :: k
        logical :: lanes

        associate (v => w%f%var(var))
            lanes = w%dialect == FORTRAN .and. .not. v%uniform .and. in_loop
            if (v%array > 0) then
                text = w%f%array(v%array)%name
                if (w%dialect == FORTRAN) then
                    text = text//'(lane, '//number(v%element)//')'
                else
                    text = text//'['//number(v%element - 1)//']'
                end if
                return
            end if
            if (v%class == V_LOCAL .or. v%class == V_COUNTER) then
                text = v%name
                if (lanes .and. w%segment_of(var) < 0) text = text//'(lane)'
                return
            end if
            text = w%f%args(v%arg)%name
            if (w%dialect == FORTRAN) then
                if (v%class == V_TABLE) then
                    text = text//'_'//v%member
                    return
                end if
                if (len(v%member) > 0) text = text//'%'//v%member
                if (v%rank == 0 .and. .not. lanes) return
                text = text//'('
                if (lanes) text = text//'lane'
                do k = 1, v%rank
                    if (k > 1 .or. lanes) text = text//', '
                    text = text//number(v%subscript(k))
                end do
                text = text//')'
            else
                if (len(v%member) > 0) text = text//'.'//v%member
                if (v%rank > 0) text = text//'['//number(v%element - 1)//']'
            end if
        end associate
    end function variable_text

    ! --------------------------------------------------------------- lanes of a CPU --

    !> The generic pick(a, b, mask) of the lane kernels, a where the bits of mask are set
    !> and b elsewhere. Its interface goes ahead of the module's contains, and its
    !> procedures behind it.
    subroutine emit_lanes_support(interfaces, procedures)
        character(:), allocatable, intent(out) :: interfaces, procedures
        character(*), parameter :: KINDS(4) = ['sp   ', 'dp   ', 'int32', 'i8   ']
        type(buffer_t) :: b
        character(:), allocatable :: kind, bits, first, second, zero
        integer :: k

        call b%line('    interface pick')
        call b%line('        module procedure pick_sp, pick_dp, pick_int32, pick_i8')
        call b%line('    end interface pick')
        interfaces = b%str()
        call b%reset()
        do k = 1, size(KINDS)
            kind = trim(KINDS(k))
            bits = trim(merge('int32', 'i8   ', k == 1 .or. k == 3))
            zero = '0_'//bits
            first = 'a'
            second = 'b'
            if (k <= 2) then
                first = 'transfer(a, '//zero//')'
                second = 'transfer(b, '//zero//')'
            end if
            call b%line('    elemental function pick_'//kind//'(a, b, mask) result(c)')
            call b%line('        '//trim(merge('real(   ', 'integer(', k <= 2))//kind// &
                '), intent(in) :: a, b')
            call b%line('        integer(int32), intent(in) :: mask')
            call b%line('        '//trim(merge('real(   ', 'integer(', k <= 2))//kind// &
                ') :: c')
            call b%line('        integer('//bits//') :: m')
            call b%line('')
            call b%line('        m = '//trim(merge('mask         ', 'int(mask, i8)', &
                bits == 'int32')))
            first = 'ior(iand('//first//', m), iand('//second//', not(m)))'
            if (k <= 2) first = 'transfer('//first//', 0.0_'//kind//')'
            call b%line('        c = '//first)
            call b%line('    end function pick_'//kind)
            call b%line('')
        end do
        call b%line('    !> Whether the mask is set in a lane.')
        call b%line('    pure logical function any_lane(mask)')
        call b%line('        integer(int32), intent(in) :: mask(lanes)')
        call b%line('        integer(int32) :: bits')
        call b%line('        integer :: lane')
        call b%line('')
        call b%line('        bits = 0')
        call b%line('        !$omp simd simdlen(lanes) reduction(ior: bits)')
        call b%line('        do lane = 1, lanes')
        call b%line('            bits = ior(bits, mask(lane))')
        call b%line('        end do')
        call b%line('        any_lane = bits /= 0')
        call b%line('    end function any_lane')
        call b%line('')
        procedures = b%str()
    end subroutine emit_lanes_support

    !> `subroutine NAME(arguments)` for a module that uses iso_c_binding and has the kinds
    !> sp, dp, i8 and int32, the constant lanes and the types of emit_type_fortran for
    !> uniform and of emit_type_lanes for varying arguments.
    subroutine emit_program_lanes(f, source)
        type(flat_t), intent(in) :: f
        character(:), allocatable, intent(out) :: source
        type(writer_t) :: w
        type(buffer_t) :: b
        character(:), allocatable :: line, dummies, name
        integer :: k, s, ty

        call optimize_program(f, .true., w%f)
        w%shown = f%origin
        allocate (w%segments(256), w%segment_of(w%f%n_var + 1024))
        w%segment_of = 0
        call find_tables(w%f)
        call open_segment(w)
        call lanes_block(w, 1, '', '')
        line = ''
        do k = 1, size(f%args)
            if (k > 1) line = line//', '
            line = line//f%args(k)%name
        end do
        dummies = ''
        do k = 1, f%n_var
            if (.not. is_table(w%f, k)) cycle
            dummies = dummies//', '//variable_text(w, k, .false.)
        end do
        if (len(dummies) > 0) call put_wrapper()
        name = f%name//trim(merge('_lanes', '      ', len(dummies) > 0))
        ! Compilers load a pointer component element by element, and a plain array in
        ! whole registers.
        call b%line('    subroutine '//name//'('//line//dummies//')')
        call put_arguments()
        do k = 1, f%n_var
            if (.not. is_table(w%f, k)) cycle
            call b%line('        '//type_text(w, f%var(k)%ty)//', intent(in) :: '// &
                variable_text(w, k, .false.)//'(*)')
        end do
        do ty = TY_SP, TY_BOOL
            call put_locals(ty, .true.)
            call put_locals(ty, .false.)
        end do
        call put_arrays()
        do k = 1, size(w%f%spline)
            call spline_declarations(w%f%spline(k), k, spline_type(w%f, k), b)
        end do
        call b%line('        integer :: lane')
        call b%line('')
        do s = 1, w%n
            call put_segment(w, s, b)
        end do
        call b%line('    end subroutine '//name)
        source = wrap_fortran_source(b%str())

    contains

        !> The procedure that hands over the tables as plain arrays.
        subroutine put_wrapper()
            integer :: i

            call b%line('    subroutine '//f%name//'('//line//')')
            call put_arguments()
            do i = 1, f%n_var
                if (.not. is_table(w%f, i)) cycle
                call b%line('        '//type_text(w, f%var(i)%ty)// &
                    ', pointer, contiguous :: '//variable_text(w, i, .false.)//'(:)')
            end do
            call b%line('')
            do i = 1, f%n_var
                if (.not. is_table(w%f, i)) cycle
                call b%line('        call c_f_pointer('//f%args(f%var(i)%arg)%name//'%'// &
                    f%var(i)%member//', '//variable_text(w, i, .false.)//', [1])')
            end do
            call b%line('        call '//f%name//'_lanes('//line//dummies//')')
            call b%line('    end subroutine '//f%name)
            call b%line('')
        end subroutine put_wrapper

        !> Arrays that calls set, with the lanes ahead.
        subroutine put_arrays()
            character(:), allocatable :: text
            logical :: used(size(w%f%array)), same(size(w%f%array))
            integer :: i, j

            do i = 1, size(used)
                used(i) = any(w%f%var(:w%f%n_var)%array == i .and. &
                    w%segment_of(:w%f%n_var) /= 0)
            end do
            do i = 1, size(used)
                if (.not. used(i)) cycle
                associate (a => w%f%array(i))
                    same = used .and. w%f%array%ty == a%ty .and. w%f%array%length == a%length
                    text = ''
                    do j = i, size(used)
                        if (.not. same(j)) cycle
                        if (len(text) > 0) text = text//', '
                        text = text//w%f%array(j)%name
                    end do
                    call put_names(b, '        '//type_text(w, a%ty)// &
                        ', dimension(lanes, '//number(a%length)//') :: ', text)
                end associate
                used = used .and. .not. same
            end do
        end subroutine put_arrays

        !> The local variables of a type, as arrays over the lanes or as scalars.
        subroutine put_locals(ty, array)
            integer, intent(in) :: ty
            logical, intent(in) :: array
            character(:), allocatable :: text, head
            integer :: i

            head = '        '//type_text(w, ty)
            if (array) head = head//', dimension(lanes)'
            text = ''
            do i = 1, w%f%n_var
                associate (v => w%f%var(i))
                    if (v%ty /= ty .or. w%segment_of(i) == 0 .or. v%array > 0) cycle
                    if (v%class /= V_LOCAL .and. v%class /= V_COUNTER) cycle
                    if (in_one_segment(w, i)) cycle
                    if (array .neqv. (w%segment_of(i) < 0 .and. .not. v%uniform)) cycle
                    if (len(text) > 0) text = text//', '
                    text = text//v%name
                end associate
            end do
            call put_names(b, head//' :: ', text)
        end subroutine put_locals

        subroutine put_arguments()
            character(:), allocatable :: text
            integer :: i

            do i = 1, size(f%args)
                associate (a => f%args(i))
                    if (len(a%type) > 0) then
                        text = 'type('//a%type// &
                            trim(merge('      ', '_lanes', a%uniform))//')'
                    else
                        text = type_text(w, a%ty)
                    end if
                    text = text//', intent('//trim(merge(merge('out  ', 'inout', &
                        f%leaf), 'in   ', a%written))//') :: '//a%name
                    if (len(a%type) == 0 .and. .not. a%uniform) then
                        text = text//'(lanes'
                        if (a%length > 0) text = text//', '//number(a%length)
                        text = text//')'
                    end if
                    call b%line('        '//text)
                end associate
            end do
        end subroutine put_arguments

    end subroutine emit_program_lanes

    !> Count how often each variable and each table is read.
    subroutine find_tables(f)
        type(flat_t), intent(inout) :: f
        integer :: k

        call count_uses(f)
        do k = 1, size(f%spline)
            associate (v => f%var(f%spline(k)%table))
                v%reads = v%reads + 1
            end associate
        end do
    end subroutine find_tables

    pure logical function is_table(f, var)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: var

        is_table = f%var(var)%class == V_TABLE .and. f%var(var)%reads > 0
    end function is_table

    subroutine put_segment(w, s, b)
        type(writer_t), intent(in) :: w
        integer, intent(in) :: s
        type(buffer_t), intent(inout) :: b
        character(:), allocatable :: pad, body, line
        integer :: first, last, ty
        logical :: has_locals

        call b%put(resolved(w, w%segments(s)%ahead%str(), .false.))
        if (w%segments(s)%body%length == 0) return
        pad = repeat('    ', w%segments(s)%indent)
        body = resolved(w, w%segments(s)%body%str(), .true.)
        call b%line(pad//'!$omp simd simdlen(lanes)')
        call b%line(pad//'do lane = 1, lanes')
        has_locals = .false.
        do ty = TY_SP, TY_BOOL
            line = names_of(ty)
            if (len(line) == 0) cycle
            if (.not. has_locals) call b%line(pad//'    block')
            has_locals = .true.
            call put_names(b, pad//'        '//type_text(w, ty)//' :: ', line)
        end do
        if (.not. has_locals) then
            call b%put(body)
        else
            call b%line('')
            first = 1
            do while (first <= len(body))
                last = first + index(body(first:), new_line('a')) - 1
                call b%put('    '//body(first:last))
                first = last + 1
            end do
            call b%line(pad//'    end block')
        end if
        call b%line(pad//'end do')

    contains

        !> The scalars that only this loop has, which one lane does not see of another.
        function names_of(kind) result(text)
            integer, intent(in) :: kind
            character(:), allocatable :: text
            integer :: k

            text = ''
            do k = 1, w%f%n_var
                associate (v => w%f%var(k))
                    if (v%ty /= kind .or. .not. in_one_segment(w, k)) cycle
                    if (w%segment_of(k) /= s) cycle
                    if (len(text) > 0) text = text//', '
                    text = text//v%name
                end associate
            end do
        end function names_of

    end subroutine put_segment

    !> Whether one loop over the lanes has all uses of a scalar.
    pure logical function in_one_segment(w, var) result(yes)
        type(writer_t), intent(in) :: w
        integer, intent(in) :: var

        associate (v => w%f%var(var))
            yes = v%class == V_LOCAL .and. v%array == 0 .and. .not. v%uniform .and. &
                w%segment_of(var) > 0
        end associate
    end function in_one_segment

    !> Declarations of the comma separated names behind `head`, in lines that end with a
    !> name.
    subroutine put_names(b, head, names)
        type(buffer_t), intent(inout) :: b
        character(*), intent(in) :: head, names
        integer, parameter :: WIDTH = 88
        integer :: first, last

        first = 1
        do while (len(head) + len(names) - first + 1 > WIDTH)
            last = first - 1 + index(names(first:first + WIDTH - len(head)), ', ', &
                back=.true.)
            if (last < first) last = first - 1 + index(names(first:)//', ', ', ')
            call b%line(head//names(first:last - 1))
            first = last + 2
        end do
        if (first <= len(names)) call b%line(head//names(first:))
    end subroutine put_names

    subroutine open_segment(w)
        type(writer_t), intent(inout) :: w
        type(segment_t), allocatable :: grown(:)

        if (w%n > 0) then
            if (w%segments(w%n)%body%length == 0 .and. &
                w%segments(w%n)%ahead%length == 0) then
                w%segments(w%n)%indent = w%indent
                return
            end if
        end if
        if (w%n == size(w%segments)) then
            allocate (grown(2*w%n))
            grown(:w%n) = w%segments
            call move_alloc(grown, w%segments)
        end if
        w%n = w%n + 1
        w%segments(w%n)%indent = w%indent
    end subroutine open_segment

    !> A line outside the loops over the lanes.
    subroutine scalar_line(w, text)
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: text

        call open_segment(w)
        if (w%segments(w%n)%body%length > 0) error stop 'scalar_line: segment in use'
        call note_uses(w, text, -1)
        call w%segments(w%n)%ahead%line(repeat('    ', w%indent)//text)
    end subroutine scalar_line

    subroutine lane_line(w, text)
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: text

        call note_uses(w, text, w%n)
        call w%segments(w%n)%body%line(repeat('    ', w%indent + 1)//text)
    end subroutine lane_line

    subroutine note_uses(w, text, segment)
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: text
        integer, intent(in) :: segment
        integer :: at, mark, last, var

        at = 1
        do
            mark = index(text(at:), '#')
            if (mark == 0) exit
            last = at + mark - 1 + index(text(at + mark:), ';')
            read (text(at + mark:last - 1), *) var
            if (w%segment_of(var) == 0) then
                w%segment_of(var) = segment
            else if (w%segment_of(var) /= segment) then
                w%segment_of(var) = -1
            end if
            at = last + 1
        end do
    end subroutine note_uses

    !> End the loop over the lanes: what follows runs after it.
    subroutine close_segment(w)
        type(writer_t), intent(inout) :: w

        if (w%segments(w%n)%body%length > 0 .or. w%segments(w%n)%ahead%length > 0) then
            call force_segment(w)
        end if
    end subroutine close_segment

    subroutine force_segment(w)
        type(writer_t), intent(inout) :: w

        call open_segment(w)
        w%segments(w%n)%indent = w%indent
    end subroutine force_segment

    integer function mask_variable(w, name) result(var)
        type(writer_t), intent(inout) :: w
        character(*), intent(in) :: name

        var = new_var(w%f, name, TY_BOOL, V_LOCAL)
        if (var > size(w%segment_of)) then
            w%segment_of = [w%segment_of, spread(0, 1, var)]
        end if
    end function mask_variable

    !> Statements of a block. mask is set in the lanes that run it, empty for all, and
    !> leaving the masks that an EXIT here clears, comma separated.
    recursive subroutine lanes_block(w, block_id, mask, leaving)
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: block_id
        character(*), intent(in) :: mask, leaving
        type(stmt_t) :: s
        type(buffer_t) :: b
        character(:), allocatable :: cond, taken, rest, item, text
        integer :: i, cut

        do i = 1, w%f%block(block_id)%n
            s = w%f%stmt(w%f%block(block_id)%stmts(i))
            text = origin_text(w%f, block_id, i, w%shown)
            if (len(text) > 0 .and. .not. w%f%var(max(1, s%var))%uniform) &
                call lane_line(w, '! '//text)
            call b%reset()
            select case (s%what)
            case (S_SET)
                call lanes_set(w, s, mask)
            case (S_IF)
                call put_expr(w, b, s%e, mask)
                cond = b%str()
                if (is_uniform(w%f, s%e) .and. block_weight(w%f, s%b1) + &
                    block_weight(w%f, s%b2) > LONG_BRANCH) then
                    call close_segment(w)
                    call scalar_line(w, 'if ('//cond//' /= 0) then')
                    call inner_block(s%b1, mask, leaving)
                    if (s%b2 > 0) then
                        call scalar_line(w, 'else')
                        call inner_block(s%b2, mask, leaving)
                    end if
                    call scalar_line(w, 'end if')
                    call close_segment(w)
                    cycle
                end if
                taken = cond
                if (len(mask) > 0) taken = 'iand('//mask//', '//taken//')'
                call branch(s%b1, taken)
                taken = 'not('//cond//')'
                if (len(mask) > 0) taken = 'iand('//mask//', '//taken//')'
                call branch(s%b2, taken)
            case (S_LOOP)
                call lanes_loop(w, s, mask)
            case (S_EXIT)
                rest = leaving
                do while (len(rest) > 0)
                    cut = index(rest, ',')
                    if (cut == 0) cut = len(rest) + 1
                    item = rest(:cut - 1)
                    rest = rest(min(cut + 1, len(rest) + 1):)
                    if (item == mask) cycle
                    call lane_line(w, item//' = iand('//item//', not('//mask//'))')
                end do
                ! An EXIT ends its block, whose own mask nothing reads any more.
                if (index(','//leaving//',', ','//mask//',') == 1) &
                    call lane_line(w, mask//' = 0')
            case (S_CALL)
                call close_segment(w)
                call scalar_line(w, 'call '//call_text(w, s%var, mask))
                call close_segment(w)
            case (S_SPLINE)
                call close_segment(w)
                call lanes_spline(w, s%var, mask)
                call close_segment(w)
            end select
        end do

    contains

        recursive subroutine inner_block(id, inner_mask, inner_leaving)
            integer, intent(in) :: id
            character(*), intent(in) :: inner_mask, inner_leaving

            w%indent = w%indent + 1
            call force_segment(w)
            call lanes_block(w, id, inner_mask, inner_leaving)
            w%indent = w%indent - 1
            call force_segment(w)
        end subroutine inner_block

        recursive subroutine branch(id, taken)
            integer, intent(in) :: id
            character(*), intent(in) :: taken
            character(:), allocatable :: mine
            integer :: var

            if (id == 0) return
            if (w%f%block(id)%n == 0) return
            var = mask_variable(w, 'on')
            mine = '#'//number(var)//';'
            call lane_line(w, mine//' = '//taken)
            if (block_weight(w%f, id) > LONG_BRANCH) then
                call close_segment(w)
                call scalar_line(w, 'if (any_lane('//mine//')) then')
                call inner_block(id, mine, leaving//','//mine)
                call scalar_line(w, 'end if')
                call close_segment(w)
            else
                call lanes_block(w, id, mine, leaving//','//mine)
            end if
        end subroutine branch

    end subroutine lanes_block

    !> name(arguments) of call `id`, where a variable stands for all lanes.
    function call_text(w, id, mask) result(text)
        type(writer_t), intent(in) :: w
        integer, intent(in) :: id
        character(*), intent(in) :: mask
        character(:), allocatable :: text
        integer :: k, i

        associate (c => w%f%call(id))
            text = ''
            if (c%masked) then
                text = ', '//mask
                if (len(mask) == 0) text = ', spread(-1_int32, 1, lanes)'
            end if
            do k = 1, size(c%whole)
                if (is_later_element(w%f, c, k)) cycle
                text = text//', '
                if (c%whole(k) > 0) then
                    text = text//w%f%args(c%whole(k))%name
                    cycle
                end if
                associate (v => w%f%var(c%scalar(k)))
                    if (c%written(k) .and. v%array > 0) then
                        text = text//w%f%array(v%array)%name
                        cycle
                    end if
                    if (v%array > 0) then
                        text = text//w%f%array(v%array)%name//'(:, '//number(v%element)//')'
                        cycle
                    end if
                    if (v%class /= V_ARGUMENT) then
                        text = text//'#'//number(c%scalar(k))//';'
                        cycle
                    end if
                    text = text//w%f%args(v%arg)%name
                    if (len(v%member) > 0) text = text//'%'//v%member
                    if (v%rank == 0) cycle
                    text = text//'(:'
                    do i = 1, v%rank
                        text = text//', '//number(v%subscript(i))
                    end do
                    text = text//')'
                end associate
            end do
            text = c%name//'('//text(3:)//')'
        end associate
    end function call_text

    !> Whether argument k of a call is part of an array whose first element stands for it.
    pure logical function is_later_element(f, c, k) result(yes)
        type(flat_t), intent(in) :: f
        type(call_t), intent(in) :: c
        integer, intent(in) :: k

        yes = .false.
        if (c%whole(k) > 0 .or. .not. c%written(k)) return
        associate (v => f%var(c%scalar(k)))
            yes = v%array > 0 .and. v%element > 1
        end associate
    end function is_later_element

    !> A variable of the lanes in a line outside of the segments.
    function lane_of(w, mask) result(text)
        type(writer_t), intent(in) :: w
        character(*), intent(in) :: mask
        character(:), allocatable :: text
        integer :: var

        read (mask(2:len(mask) - 1), *) var
        text = w%f%var(var)%name//'(lane)'
        if (w%f%var(var)%class /= V_LOCAL) text = variable_text(w, var, .true.)
    end function lane_of

    logical function is_uniform(f, e)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: e
        logical :: same

        same = .true.
        call for_each_var(f, e, check)
        is_uniform = same

    contains

        subroutine check(var)
            integer, intent(in) :: var

            same = same .and. f%var(var)%uniform
        end subroutine check

    end function is_uniform

    subroutine lanes_set(w, s, mask)
        type(writer_t), intent(inout) :: w
        type(stmt_t), intent(in) :: s
        character(*), intent(in) :: mask
        type(buffer_t) :: b
        character(:), allocatable :: name

        name = '#'//number(s%var)//';'
        if (w%f%var(s%var)%uniform) then
            call put_expr(w, b, s%e, '')
            call note_uses(w, name//b%str(), -1)
            call w%segments(w%n)%ahead%line(repeat('    ', w%indent)//name//' = '//b%str())
        else if (len(mask) == 0 .or. s%free) then
            call put_expr(w, b, s%e, mask)
            call lane_line(w, name//' = '//b%str())
        else
            call put_expr(w, b, s%e, mask)
            call lane_line(w, name//' = pick('//b%str()//', '//name//', '//mask//')')
        end if
    end subroutine lanes_set

    recursive subroutine lanes_loop(w, s, mask)
        type(writer_t), intent(inout) :: w
        type(stmt_t), intent(in) :: s
        character(*), intent(in) :: mask
        type(buffer_t) :: lo, hi
        character(:), allocatable :: mine
        integer :: var

        var = mask_variable(w, 'active')
        mine = '#'//number(var)//';'
        if (len(mask) > 0) then
            call lane_line(w, mine//' = '//mask)
        else
            call lane_line(w, mine//' = -1')
        end if
        call close_segment(w)
        if (s%var > 0) then
            call put_expr(w, lo, s%e, '')
            call put_expr(w, hi, s%e2, '')
            call scalar_line(w, 'do #'//number(s%var)//'; = '//lo%str()//', '//hi%str())
        else
            call scalar_line(w, 'do')
        end if
        w%indent = w%indent + 1
        call force_segment(w)
        call scalar_line(w, 'if (.not. any_lane('//mine//')) exit')
        call force_segment(w)
        call lanes_block(w, s%b1, mine, mine)
        w%indent = w%indent - 1
        call force_segment(w)
        call scalar_line(w, 'end do')
        call close_segment(w)
    end subroutine lanes_loop

    ! Orders of the derivative in x_1 and in (x_2, x_3) of each result, the latter as the
    ! column of the sums over the angles 00 10 01 20 11 02.
    pure integer function first_order(m)
        integer, intent(in) :: m
        integer, parameter :: ORDER(10) = [0, 1, 0, 0, 2, 1, 1, 0, 0, 0]

        first_order = ORDER(m)
    end function first_order

    pure integer function angle_column(m)
        integer, intent(in) :: m
        integer, parameter :: COLUMN(10) = [1, 1, 2, 3, 1, 2, 3, 4, 5, 6]

        angle_column = COLUMN(m)
    end function angle_column

    subroutine spline_declarations(p, id, ty, b)
        type(spline_t), intent(in) :: p
        integer, intent(in) :: id, ty
        type(buffer_t), intent(inout) :: b
        character(:), allocatable :: n, rows, line, kind
        integer :: i

        n = number(id)
        rows = number(p%n*p%nq)
        ! Whole registers, so that the loops over a row have no remainder.
        call b%line('        integer, parameter :: row'//n//' = (('//rows// &
            ' + lanes - 1)/lanes)*lanes')
        kind = 'real('//kind_text(ty)//') :: '
        call b%line('        '//kind//'line'//n//'(row'//n//', '//number(p%orders)// &
            ', '//number(p%n)//'), plane'//n//'(row'//n//', '//columns(p)//', lanes), across'// &
            n//'(lanes, '//rows//', '//columns(p)//')')
        line = ''
        do i = 1, p%n
            if (i > 1) line = line//', '
            line = line//'at'//n//'_'//number(i)
        end do
        call b%line('        integer(i8) :: corner'//n//', '//line)
        call b%line('        integer :: j'//n//', m'//n)
    end subroutine spline_declarations

    pure integer function spline_type(f, id) result(ty)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: id

        ty = f%var(f%spline(id)%sums(1, 1))%ty
    end function spline_type

    pure function columns(p) result(text)
        type(spline_t), intent(in) :: p
        character(:), allocatable :: text

        text = trim(merge('6', '3', p%orders == 3))
    end function columns

    !> The two angles are contracted for one lane at a time over whole rows of
    !> coefficients, x_1 across the lanes.
    subroutine lanes_spline(w, id, mask)
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: id
        character(*), intent(in) :: mask
        character(:), allocatable :: n, line, table
        integer :: i, d, q, m

        associate (p => w%f%spline(id))
            n = number(id)
            table = variable_text(w, p%table, .false.)
            call note(p%corner)
            call scalar_line(w, 'do lane = 1, lanes')
            w%indent = w%indent + 1
            line = '#'//number(p%corner)//';'
            if (len(mask) > 0) then
                call note_uses(w, mask, -1)
                line = 'merge('//of(p%corner)//', 0_'// &
                    kind_text(w%f%var(p%corner)%ty)//', '//lane_of(w, mask)//' /= 0)'
            else
                line = of(p%corner)
            end if
            call scalar_line(w, 'corner'//n//' = '//line)
            call scalar_line(w, 'do j'//n//' = 1, '//number(p%n))
            do i = 1, p%n
                line = '    at'//n//'_'//number(i)//' = corner'//n//' + (j'//n//' - 1)*'// &
                    of(p%stride2)
                if (i > 1) line = line//' + '
                if (i > 2) line = line//number(i - 1)//'*'
                if (i > 1) line = line//of(p%stride3)
                call scalar_line(w, line)
            end do
            call scalar_line(w, '    !$omp simd')
            call scalar_line(w, '    do m'//n//' = 1, row'//n)
            do d = 1, p%orders
                line = '        line'//n//'(m'//n//', '//number(d)//', j'//n//') = '
                do i = 1, p%n
                    if (i > 1) line = line//' + '
                    line = line//of(p%w(i, d, 3))//'*'//table//'(at'//n//'_'// &
                        number(i)//' + m'//n//')'
                end do
                call scalar_line(w, line)
            end do
            call scalar_line(w, '    end do')
            call scalar_line(w, 'end do')
            call scalar_line(w, '!$omp simd')
            call scalar_line(w, 'do m'//n//' = 1, row'//n)
            do m = 1, merge(6, 3, p%orders == 3)
                line = '    plane'//n//'(m'//n//', '//number(m)//', lane) = '
                do i = 1, p%n
                    if (i > 1) line = line//' + '
                    line = line//of(p%w(i, 1 + second_order(m), 2))//'*line'//n// &
                        '(m'//n//', '//number(1 + third_order(m))//', '//number(i)//')'
                end do
                call scalar_line(w, line)
            end do
            call scalar_line(w, 'end do')
            w%indent = w%indent - 1
            call scalar_line(w, 'end do')
            call scalar_line(w, 'do j'//n//' = 1, '//columns(p))
            call scalar_line(w, '    do m'//n//' = 1, '//number(p%n*p%nq))
            call scalar_line(w, '        !$omp simd simdlen(lanes)')
            call scalar_line(w, '        do lane = 1, lanes')
            call scalar_line(w, '            across'//n//'(lane, m'//n//', j'//n// &
                ') = plane'//n//'(m'//n//', j'//n//', lane)')
            call scalar_line(w, '        end do')
            call scalar_line(w, '    end do')
            call scalar_line(w, 'end do')
            call force_segment(w)
            do q = 1, p%nq
                call force_segment(w)
                do m = 1, p%results
                    if (w%f%var(p%sums(q, m))%reads == 0) cycle
                    line = '#'//number(p%sums(q, m))//'; = '
                    do i = 1, p%n
                        if (i > 1) line = line//' + '
                        line = line//'#'//number(p%w(i, 1 + first_order(m), 1))// &
                            ';*across'//n//'(lane, '//number((i - 1)*p%nq + q)//', '// &
                            number(angle_column(m))//')'
                    end do
                    call lane_line(w, line)
                end do
            end do
        end associate

    contains

        subroutine note(var)
            integer, intent(in) :: var

            call note_uses(w, '#'//number(var)//';', -1)
        end subroutine note

        function of(var) result(text)
            integer, intent(in) :: var
            character(:), allocatable :: text

            call note(var)
            text = variable_text(w, var, .true.)
        end function of

    end subroutine lanes_spline

    !> Orders in x_2 and x_3 of the columns 00 10 01 20 11 02.
    pure integer function second_order(m)
        integer, intent(in) :: m
        integer, parameter :: ORDER(6) = [0, 1, 0, 2, 1, 0]

        second_order = ORDER(m)
    end function second_order

    pure integer function third_order(m)
        integer, intent(in) :: m
        integer, parameter :: ORDER(6) = [0, 0, 1, 0, 1, 2]

        third_order = ORDER(m)
    end function third_order

    ! ----------------------------------------------------------------------- types --

    !> The derived type NAME of a program as an interoperable Fortran type, whose tables
    !> are addresses.
    subroutine emit_type_fortran(p, name, source, ok)
        type(program_t), intent(in) :: p
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source
        logical, intent(out) :: ok

        call emit_type(p, name, .false., .true., source, ok)
    end subroutine emit_type_fortran

    !> The same as NAME_lanes with one value per lane in every member.
    subroutine emit_type_lanes(p, name, source, ok)
        type(program_t), intent(in) :: p
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source
        logical, intent(out) :: ok

        call emit_type(p, name, .true., .true., source, ok)
    end subroutine emit_type_lanes

    !> The same as a structure for a device and its C++ host, with the layout of
    !> emit_type_fortran.
    subroutine emit_type_device(p, name, source, ok)
        type(program_t), intent(in) :: p
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source
        logical, intent(out) :: ok

        call emit_type(p, name, .false., .false., source, ok)
    end subroutine emit_type_device

    !> ok is false without the type or with a bound that is no number.
    subroutine emit_type(p, name, lanes, fortran_text, source, ok)
        type(program_t), intent(in) :: p
        character(*), intent(in) :: name
        logical, intent(in) :: lanes, fortran_text
        character(:), allocatable, intent(out) :: source
        logical, intent(out) :: ok
        type(buffer_t) :: b
        character(:), allocatable :: type_name, shape
        integer :: t, k, node, count

        source = ''
        ok = .false.
        do t = 1, size(p%types)
            if (p%types(t)%name == name) exit
        end do
        if (t > size(p%types)) return
        if (.not. fortran_text) then
            call b%line('struct '//name//' {')
        else if (lanes) then
            call b%line('    type :: '//name//'_lanes')
        else
            call b%line('    type, bind(c) :: '//name)
        end if
        do k = 1, size(p%types(t)%members)
            associate (m => p%types(t)%members(k))
                type_name = member_type(m, fortran_text)
                if (len(type_name) == 0) return
                if (m%table) then
                    if (fortran_text) then
                        call b%line('        type(c_ptr) :: '//m%name)
                    else
                        call b%line('  FG_TABLE const '//type_name//' *'//m%name//';')
                    end if
                    cycle
                end if
                shape = ''
                count = 1
                node = m%shape
                do while (node > 0)
                    if (p%nodes(node)%what /= N_INT) return
                    count = count*int(p%nodes(node)%ival)
                    shape = shape//', '//number(int(p%nodes(node)%ival))
                    node = p%nodes(node)%next
                end do
                if (fortran_text) then
                    if (lanes) shape = ', lanes'//shape
                    if (len(shape) > 0) shape = '('//shape(3:)//')'
                    call b%line('        '//type_name//' :: '//m%name//shape)
                else
                    if (len(shape) > 0) shape = '['//number(count)//']'
                    call b%line('  '//type_name//' '//m%name//shape//';')
                end if
            end associate
        end do
        if (.not. fortran_text) then
            call b%line('};')
        else
            call b%line('    end type '//name//trim(merge('_lanes', '      ', lanes)))
        end if
        source = b%str()
        ok = .true.
    end subroutine emit_type

    !> Type of a member, empty if it has no counterpart on all sides.
    pure function member_type(m, fortran_text) result(text)
        type(decl_t), intent(in) :: m
        logical, intent(in) :: fortran_text
        character(:), allocatable :: text
        integer :: ty

        text = ''
        select case (m%base//' '//m%kind)
        case ('real sp'); ty = TY_SP
        case ('real dp'); ty = TY_DP
        case ('integer '); ty = TY_I4
        case ('integer i8'); ty = TY_I8
        case default; return
        end select
        select case (ty)
        case (TY_SP); text = trim(merge('real(sp)', 'float   ', fortran_text))
        case (TY_DP); text = trim(merge('real(dp) ', 'fg_double', fortran_text))
        case (TY_I4); text = trim(merge('integer(int32)', 'int           ', fortran_text))
        case (TY_I8); text = trim(merge('integer(i8)', 'FG_LONG    ', fortran_text))
        end select
    end function member_type

    !> The macros and functions that the device sources use, for CUDA, Metal and the C++
    !> compiler of the host.
    function emit_device_prelude() result(source)
        character(:), allocatable :: source
        type(buffer_t) :: b
        integer :: i
        character(100), parameter :: TEXT(*) = [character(100) :: &
            '#ifndef FG_DEVICE', &
            '#ifdef __METAL_VERSION__', &
            '// Metal has no double. A pair of floats of its size takes its place, with 48 bits of', &
            '// precision. It needs exact arithmetic without the reordering of fast math.', &
            'struct alignas(8) fg_double {', &
            '  float h, l;', &
            '  fg_double() = default;', &
            '  constexpr fg_double(float a) : h(a), l(0.0f) {}', &
            '  constexpr fg_double(float a, float b) : h(a), l(b) {}', &
            '  fg_double(int a) : h(a), l(a - (int)h) {}', &
            '  fg_double(long a) : h(a), l(a - (long)h) {}', &
            '  explicit operator float() const { return h; }', &
            '  explicit operator float() const device { return h; }', &
            '  // Towards zero, for whole numbers and for the numbers of grid cells.', &
            '  explicit operator int() const {', &
            '    return (int)h - (metal::trunc(h) == h && h * l < 0.0f);', &
            '  }', &
            '  explicit operator long() const { return (long)h + (long)l; }', &
            '};', &
            '#define FG_DEVICE inline __attribute__((always_inline))', &
            '#define FG_OUTLINE __attribute__((noinline))', &
            '#define FG_LOCAL thread', &
            '#define FG_TABLE device', &
            '#define FG_UNROLL _Pragma("unroll")', &
            '#define FG_LONG long', &
            '#define FG_ULONG ulong', &
            '#define FG_DP(value, high, low) fg_double(high, low)', &
            'using namespace metal;', &
            'FG_DEVICE int fg_bits(float a) { return as_type<int>(a); }', &
            'FG_DEVICE float fg_from_bits(int a) { return as_type<float>(a); }', &
            'FG_DEVICE fg_double fg_quick_sum(float a, float b) {', &
            '  const float s = a + b;', &
            '  return fg_double(s, b - (s - a));', &
            '}', &
            'FG_DEVICE fg_double fg_sum(float a, float b) {', &
            '  const float s = a + b, v = s - a;', &
            '  return fg_double(s, (a - (s - v)) + (b - v));', &
            '}', &
            'FG_DEVICE fg_double operator-(fg_double a) { return fg_double(-a.h, -a.l); }', &
            'FG_DEVICE fg_double operator+(fg_double a, fg_double b) {', &
            '  const fg_double s = fg_sum(a.h, b.h), t = fg_sum(a.l, b.l);', &
            '  const fg_double u = fg_quick_sum(s.h, s.l + t.h);', &
            '  return fg_quick_sum(u.h, u.l + t.l);', &
            '}', &
            'FG_DEVICE fg_double operator-(fg_double a, fg_double b) { return a + (-b); }', &
            'FG_DEVICE fg_double operator*(fg_double a, fg_double b) {', &
            '  const float p = a.h * b.h;', &
            '  return fg_quick_sum(p, fma(a.h, b.h, -p) + (a.h * b.l + a.l * b.h));', &
            '}', &
            'FG_DEVICE fg_double operator/(fg_double a, fg_double b) {', &
            '  const float q = a.h / b.h;', &
            '  const fg_double r = a - b * fg_double(q);', &
            '  return fg_quick_sum(q, r.h / b.h);', &
            '}', &
            'FG_DEVICE bool operator<(fg_double a, fg_double b) {', &
            '  return a.h < b.h || (a.h == b.h && a.l < b.l);', &
            '}', &
            'FG_DEVICE bool operator<=(fg_double a, fg_double b) {', &
            '  return a.h < b.h || (a.h == b.h && a.l <= b.l);', &
            '}', &
            'FG_DEVICE bool operator>(fg_double a, fg_double b) { return b < a; }', &
            'FG_DEVICE bool operator>=(fg_double a, fg_double b) { return b <= a; }', &
            'FG_DEVICE fg_double fmin(fg_double a, fg_double b) { return a < b ? a : b; }', &
            'FG_DEVICE fg_double fmax(fg_double a, fg_double b) { return a > b ? a : b; }', &
            'FG_DEVICE fg_double fabs(fg_double a) { return a.h < 0.0f ? -a : a; }', &
            'FG_DEVICE fg_double floor(fg_double a) {', &
            '  const float f = floor(a.h);', &
            '  return f == a.h ? fg_quick_sum(f, floor(a.l)) : fg_double(f);', &
            '}', &
            'FG_DEVICE fg_double trunc(fg_double a) { return a.h < 0.0f ? -floor(-a) : floor(a); }', &
            'FG_DEVICE fg_double sqrt(fg_double a) {', &
            '  if (!(a.h > 0.0f)) return fg_double(sqrt(a.h));', &
            '  const float root = sqrt(a.h);', &
            '  const fg_double rest = a - fg_double(root) * fg_double(root);', &
            '  return fg_quick_sum(root, rest.h / (2.0f * root));', &
            '}', &
            '#else', &
            '#include <stdint.h>', &
            '#define FG_LOCAL', &
            '#define FG_TABLE', &
            '#define FG_LONG int64_t', &
            '#define FG_ULONG uint64_t', &
            '#define FG_DP(value, high, low) (value)', &
            'typedef double fg_double;', &
            '#ifdef __CUDACC__', &
            '#define FG_DEVICE __device__ __forceinline__', &
            '#define FG_OUTLINE __device__ __noinline__', &
            '#define FG_UNROLL _Pragma("unroll")', &
            '#define fg_bits __float_as_int', &
            '#define fg_from_bits __int_as_float', &
            '#else', &
            '#include <algorithm>', &
            '#include <cmath>', &
            '#include <cstring>', &
            '#define FG_DEVICE static inline', &
            '#define FG_OUTLINE static inline', &
            '#define FG_UNROLL', &
            'using std::fabs, std::floor, std::fma, std::fmax, std::fmin, std::max, std::min;', &
            'using std::sqrt, std::trunc;', &
            'FG_DEVICE int fg_bits(float a) {', &
            '  int b;', &
            '  memcpy(&b, &a, sizeof b);', &
            '  return b;', &
            '}', &
            'FG_DEVICE float fg_from_bits(int a) {', &
            '  float b;', &
            '  memcpy(&b, &a, sizeof b);', &
            '  return b;', &
            '}', &
            '#endif', &
            '#endif', &
            'template <int n>', &
            'FG_DEVICE void fg_load(FG_TABLE const float *p, FG_LOCAL float (&c)[n]) {', &
            '  FG_UNROLL for (int i = 0; i < n; ++i) c[i] = p[i];', &
            '}', &
            '#endif']

        do i = 1, size(TEXT)
            call b%line(trim(TEXT(i)))
        end do
        source = b%str()
    end function emit_device_prelude

    ! ------------------------------------------------------------- thread of a device --

    !> `FG_DEVICE void NAME(arguments)` for one point, after the text of
    !> emit_device_prelude and the types of emit_type_device.
    subroutine emit_program_device(f, source)
        type(flat_t), intent(in) :: f
        character(:), allocatable, intent(out) :: source
        type(writer_t) :: w
        type(buffer_t) :: b, text
        character(:), allocatable :: line
        integer :: k, ty, count

        call optimize_program(f, .false., w%f)
        w%shown = f%origin
        w%dialect = DEVICE
        w%indent = 1
        allocate (w%segments(0), w%segment_of(w%f%n_var))
        w%segment_of = 0
        call find_tables(w%f)
        call device_block(w, 1, text)
        line = trim(merge('FG_OUTLINE', 'FG_DEVICE ', f%out_of_line))//' void '//f%name//'('
        do k = 1, size(f%args)
            associate (a => f%args(k))
                if (k > 1) line = line//', '
                if (.not. a%written) then
                    if (len(a%type) == 0) then
                        line = line//'const '//type_text(w, a%ty)//' '//a%name
                        cycle
                    end if
                    line = line//'const '
                end if
                line = line//'FG_LOCAL '
                if (len(a%type) > 0) then
                    line = line//a%type
                else
                    line = line//type_text(w, a%ty)
                end if
                line = line//trim(merge(' *', ' &', a%length > 0))//a%name
            end associate
        end do
        call b%line(line//') {')
        call note_uses(w, text%str(), 1)
        do ty = TY_SP, TY_BOOL
            line = ''
            count = 0
            do k = 1, w%f%n_var
                if (w%f%var(k)%class /= V_LOCAL .or. w%f%var(k)%ty /= ty) cycle
                if (w%segment_of(k) == 0 .or. w%f%var(k)%constant) cycle
                if (w%f%var(k)%array > 0) cycle
                if (len(line) + len(w%f%var(k)%name) > 70) then
                    call b%line('  '//type_text(w, ty)//' '//line//';')
                    line = ''
                    count = 0
                end if
                if (count > 0) line = line//', '
                count = count + 1
                line = line//w%f%var(k)%name
            end do
            if (count > 0) call b%line('  '//type_text(w, ty)//' '//line//';')
        end do
        call b%put(resolved(w, text%str(), .false.))
        call b%line('}')
        source = wrap_c_source(b%str())
    end subroutine emit_program_device

    recursive subroutine device_block(w, block_id, b)
        type(writer_t), intent(inout) :: w
        integer, intent(in) :: block_id
        type(buffer_t), intent(inout) :: b
        type(stmt_t) :: s
        character(:), allocatable :: pad, counter, arguments, text
        integer :: i, k

        pad = repeat('  ', w%indent)
        do i = 1, w%f%block(block_id)%n
            s = w%f%stmt(w%f%block(block_id)%stmts(i))
            text = origin_text(w%f, block_id, i, w%shown)
            if (len(text) > 0) call b%line(pad//'// '//text)
            select case (s%what)
            case (S_SET)
                call b%put(pad)
                if (w%f%var(s%var)%constant) &
                    call b%put('const '//type_text(w, w%f%var(s%var)%ty)//' ')
                call b%put('#'//number(s%var)//'; = ')
                call put_expr(w, b, s%e, '')
                call b%line(';')
            case (S_IF)
                call b%put(pad//'if (')
                call put_expr(w, b, s%e, '')
                call b%line(') {')
                w%indent = w%indent + 1
                call device_block(w, s%b1, b)
                if (s%b2 > 0) then
                    call b%line(pad//'} else {')
                    call device_block(w, s%b2, b)
                end if
                w%indent = w%indent - 1
                call b%line(pad//'}')
            case (S_LOOP)
                if (s%var > 0) then
                    counter = '#'//number(s%var)//';'
                    call b%put(pad//'for (int '//counter//' = ')
                    call put_expr(w, b, s%e, '')
                    call b%put('; '//counter//' <= ')
                    call put_expr(w, b, s%e2, '')
                    call b%line('; ++'//counter//') {')
                else
                    call b%line(pad//'for (;;) {')
                end if
                w%indent = w%indent + 1
                call device_block(w, s%b1, b)
                w%indent = w%indent - 1
                call b%line(pad//'}')
            case (S_EXIT)
                call b%line(pad//'break;')
            case (S_CALL)
                if (w%f%call(s%var)%leaf) then
                    call device_leaf_call(w, w%f%call(s%var), pad, b)
                    cycle
                end if
                ! A structure whose address leaves the function would stay in memory, so
                ! the callee works on a copy.
                call b%line(pad//'{')
                arguments = ''
                associate (c => w%f%call(s%var))
                    if (c%masked) arguments = 'true'
                    do k = 1, size(c%whole)
                        if (len(arguments) > 0) arguments = arguments//', '
                        if (c%whole(k) == 0) then
                            arguments = arguments//'#'//number(c%scalar(k))//';'
                        else if (c%written(k)) then
                            associate (a => w%f%args(c%whole(k)))
                                call b%line(pad//'  '//a%type//' '//a%name//'_copy = '// &
                                    a%name//';')
                                arguments = arguments//a%name//'_copy'
                            end associate
                        else
                            arguments = arguments//w%f%args(c%whole(k))%name
                        end if
                    end do
                    call b%line(pad//'  '//c%name//'('//arguments//');')
                    do k = 1, size(c%whole)
                        if (c%whole(k) == 0 .or. .not. c%written(k)) cycle
                        associate (a => w%f%args(c%whole(k)))
                            call b%line(pad//'  '//a%name//' = '//a%name//'_copy;')
                        end associate
                    end do
                end associate
                call b%line(pad//'}')
            case (S_SPLINE)
                call device_spline(w, s%var, b)
            end select
        end do
    end subroutine device_block

    !> The arrays for the results are declared at the call, which nothing else sets.
    subroutine device_leaf_call(w, c, pad, b)
        type(writer_t), intent(in) :: w
        type(call_t), intent(in) :: c
        character(*), intent(in) :: pad
        type(buffer_t), intent(inout) :: b
        character(:), allocatable :: arguments
        integer :: k

        arguments = ''
        do k = 1, size(c%scalar)
            if (is_later_element(w%f, c, k)) cycle
            if (len(arguments) > 0) arguments = arguments//', '
            associate (v => w%f%var(c%scalar(k)))
                if (c%written(k) .and. v%array > 0) then
                    associate (a => w%f%array(v%array))
                        call b%line(pad//type_text(w, a%ty)//' '//a%name//'['// &
                            number(a%length)//'];')
                        arguments = arguments//a%name
                    end associate
                else
                    arguments = arguments//'#'//number(c%scalar(k))//';'
                end if
            end associate
        end do
        call b%line(pad//c%name//'('//arguments//');')
    end subroutine device_leaf_call

    !> Nested sums that the compiler unrolls, x_1 innermost.
    subroutine device_spline(w, id, b)
        type(writer_t), intent(in) :: w
        integer, intent(in) :: id
        type(buffer_t), intent(inout) :: b
        character(:), allocatable :: pad, inner, n, size_c, line, real, term
        character(16) :: weight(3, 3)
        logical :: single
        integer :: x, d, i, q, m, planes

        pad = repeat('  ', w%indent)
        associate (p => w%f%spline(id))
            n = number(p%n)
            size_c = number(p%n*p%nq)
            real = type_text(w, spline_type(w%f, id))
            single = spline_type(w%f, id) == TY_SP
            planes = merge(6, 3, p%orders == 3)
            call b%line(pad//'{')
            do x = 1, 3
                do d = 1, p%orders
                    weight(d, x) = column_name(p%w(:, d, x))
                    if (len_trim(weight(d, x)) > 0) cycle
                    weight(d, x) = 'w'//number(x)//number(d - 1)
                    line = pad//'  const '//real//' '//trim(weight(d, x))//'['//n//'] = {'
                    do i = 1, p%n
                        if (i > 1) line = line//', '
                        line = line//'#'//number(p%w(i, d, x))//';'
                    end do
                    call b%line(line//'};')
                end do
            end do
            call b%line(pad//'  '//real//' sum'//shape_of(p%results)//' = {};')
            call b%line(pad//'  FG_UNROLL for (int k = 0; k < '//n//'; ++k) {')
            call b%line(pad//'    '//real//' plane'//shape_of(planes)//' = {};')
            call b%line(pad//'    FG_UNROLL for (int j = 0; j < '//n//'; ++j) {')
            call b%line(pad//'      float c['//size_c//'];')
            call b%line(pad//'      fg_load<'//size_c//'>(#'//number(p%table)//'; + #'// &
                number(p%corner)//'; + k * #'//number(p%stride3)//'; + j * #'// &
                number(p%stride2)//';, c);')
            inner = pad//'      '
            if (p%nq > 1) then
                call b%line(inner//'FG_UNROLL for (int q = 0; q < '//number(p%nq)// &
                    '; ++q) {')
                inner = inner//'  '
            end if
            do d = 1, p%orders
                term = trim(weight(d, 1))//'[0] * '//coefficient(0)
                do i = 1, p%n - 1
                    term = fused(trim(weight(d, 1))//'['//number(i)//']', &
                        coefficient(i), term)
                end do
                call b%line(inner//'const '//real//' line'//number(d - 1)//' = '//term//';')
            end do
            ! Sums over a plane of x_1 and x_2 with the orders 00 10 01 20 11 02.
            do m = 1, planes
                line = 'plane'//at('q', m)
                call b%line(inner//line//' = '//fused(trim(weight(1 + third_order(m), 2))// &
                    '[j]', 'line'//number(second_order(m)), line)//';')
            end do
            if (p%nq > 1) call b%line(pad//'      }')
            call b%line(pad//'    }')
            inner = pad//'    '
            if (p%nq > 1) then
                call b%line(inner//'FG_UNROLL for (int q = 0; q < '//number(p%nq)// &
                    '; ++q) {')
                inner = inner//'  '
            end if
            do m = 1, p%results
                line = 'sum'//at('q', m)
                call b%line(inner//line//' = '//fused(trim(weight(1 + phi_order(m), 3))// &
                    '[k]', 'plane'//at('q', plane_column(m)), line)//';')
            end do
            if (p%nq > 1) call b%line(pad//'    }')
            call b%line(pad//'  }')
            do q = 0, p%nq - 1
                do m = 1, p%results
                    if (w%f%var(p%sums(q + 1, m))%reads == 0) cycle
                    call b%line(pad//'  #'//number(p%sums(q + 1, m))//'; = sum'// &
                        at(number(q), m)//';')
                end do
            end do
            call b%line(pad//'}')
        end associate

    contains

        !> The array that holds just these weights, or nothing.
        function column_name(var) result(text)
            integer, intent(in) :: var(:)
            character(:), allocatable :: text
            integer :: at_1

            text = ''
            at_1 = w%f%var(var(1))%array
            if (at_1 == 0) return
            if (any(w%f%var(var)%array /= at_1)) return
            if (any(w%f%var(var)%element /= [(i, i=1, size(var))])) return
            text = w%f%array(at_1)%name
        end function column_name

        !> Sizes and positions, with the quantity ahead if there are several.
        function shape_of(columns) result(text)
            integer, intent(in) :: columns
            character(:), allocatable :: text

            text = '['//number(columns)//']'
            if (w%f%spline(id)%nq > 1) text = '['//number(w%f%spline(id)%nq)//']'//text
        end function shape_of

        function at(quantity, column) result(text)
            character(*), intent(in) :: quantity
            integer, intent(in) :: column
            character(:), allocatable :: text

            text = '['//number(column - 1)//']'
            if (w%f%spline(id)%nq > 1) text = '['//quantity//']'//text
        end function at

        !> The coefficient of quantity q at the node of x_1.
        function coefficient(node) result(text)
            integer, intent(in) :: node
            character(:), allocatable :: text

            text = 'c['//number(node*w%f%spline(id)%nq)
            if (w%f%spline(id)%nq > 1) text = text//' + q'
            text = text//']'
        end function coefficient

        !> a*b + c, which only single precision has as a function on every device.
        function fused(a, b, c) result(text)
            character(*), intent(in) :: a, b, c
            character(:), allocatable :: text

            if (single) then
                text = 'fma('//a//', '//b//', '//c//')'
            else
                text = '('//a//' * '//b//' + '//c//')'
            end if
        end function fused

    end subroutine device_spline

    !> Order in x_3 of a result, and the column of the sums over x_1 and x_2.
    pure integer function phi_order(m)
        integer, intent(in) :: m
        integer, parameter :: ORDER(10) = [0, 0, 0, 1, 0, 0, 1, 0, 1, 2]

        phi_order = ORDER(m)
    end function phi_order

    pure integer function plane_column(m)
        integer, intent(in) :: m
        integer, parameter :: COLUMN(10) = [1, 2, 3, 1, 4, 5, 2, 6, 3, 1]

        plane_column = COLUMN(m)
    end function plane_column

end module fortgen_program_emit

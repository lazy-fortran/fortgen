module fortgen_program_flatten
    !! From the nodes of a kernel program to straight code for one instance of one
    !! procedure: loops over constant ranges without EXIT are unrolled, arrays and derived
    !! types split into scalars, and branches on constants decided. A call is inlined,
    !! unless it repeats a long one with the same constants. Then the procedure becomes a
    !! part of its own that both call. A formula, which only computes results from
    !! scalars, becomes a leaf that is shared already if it is short.
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use fortgen_string, only: str_t, str, chars
    use fortgen_program_parse
    use fortgen_program_ir
    implicit none
    private

    public :: instance_t, flatten_program

    !> What to make of a procedure: the name of the result, the values of the arguments
    !> known now as `name=value`, the arguments that all lanes share, and kinds that
    !> replace those of the program as `wp=dp`. A procedure in `external` as `name=result`
    !> is not inlined: the code calls its instance `result`, without the arguments that
    !> are constant. In a vector register that call is made for all lanes, so the
    !> procedure needs an argument that tells which ones take part.
    type :: instance_t
        type(str_t) :: name, procedure
        type(str_t), allocatable :: bind(:), uniform(:), kinds(:), external(:)
        !> The compiler of a device shall not inline the calls of a rare branch.
        logical :: out_of_line = .false.
    end type instance_t

    integer, parameter :: MAX_RANK = 3
    !> Statements from which a repeated procedure becomes a part, and a repeated formula
    !> a leaf, and with which the body of a loop is long.
    integer, parameter :: LONG_PROCEDURE = 100, LONG_LEAF = 12, LONG_BODY = 150
    !> Intrinsic functions that take the counter of a loop as a variable.
    character(5), parameter :: PLAIN(7) = [character(5) :: 'abs', 'int', 'max', 'merge', &
        'min', 'mod', 'real']
    !> The key of a leaf starts with this, that of a part with the name of a procedure.
    character, parameter :: LEAF = '='

    !> A name in scope. elem holds one expression per element, a variable if the name can
    !> be assigned. A derived type has members instead.
    type :: entity_t
        character(:), allocatable :: name, type
        integer :: ty = TY_NONE, rank = 0
        integer :: low(MAX_RANK) = 1, extent(MAX_RANK) = 1
        logical :: table = .false.
        integer, allocatable :: elem(:)
        type(entity_t), allocatable :: member(:)
    end type entity_t

    type :: scope_t
        type(entity_t), allocatable :: names(:)
        integer :: depth = 0
    end type scope_t

    !> Value of an expression: elements of one type in array order.
    type :: value_t
        integer :: ty = TY_NONE, rank = 0
        integer :: extent(MAX_RANK) = 1
        integer, allocatable :: elem(:)
    end type value_t

    type :: state_t
        type(program_t) :: p
        type(flat_t) :: f
        type(instance_t) :: instance
        type(scope_t) :: global
        integer :: here = 1
        logical :: ok = .true.
        character(:), allocatable :: message
        !> Calls with the same key do the same with their variables. Parts are what the
        !> instance calls, `part_key` the call of each, empty in the count of the calls.
        type(str_t), allocatable :: key(:), part_key(:)
        integer, allocatable :: calls(:), length(:)
        type(flat_t), allocatable :: parts(:)
        !> Loops over constant bounds whose bodies are too long for a copy per turn.
        integer, allocatable :: long_loops(:)
        logical :: counting = .true.
    end type state_t

    !> The variables of a call in the order of the dummies: key describes the pattern,
    !> actual is the variable of the caller for each scalar that the part has as argument.
    type :: binding_t
        character(:), allocatable :: key
        integer, allocatable :: actual(:), whole(:)
        logical :: possible = .true.
    end type binding_t

contains

    !> The code of an instance in the last of `parts`, behind the parts that it calls.
    subroutine flatten_program(p, instance, parts, ok, message)
        type(program_t), intent(in) :: p
        type(instance_t), intent(in) :: instance
        type(flat_t), allocatable, intent(out) :: parts(:)
        logical, intent(out) :: ok
        character(:), allocatable, intent(out) :: message
        type(state_t) :: blank, s
        integer, allocatable :: long(:)
        integer :: k

        call start(blank, p, instance)
        allocate (blank%key(0), blank%part_key(0), blank%calls(0), blank%length(0))
        allocate (blank%parts(0), blank%long_loops(0))
        s = blank
        call flatten_instance(s)
        do while (s%ok)
            long = [(merge(LONG_LEAF, LONG_PROCEDURE, index(chars(s%key(k)), LEAF) == 1), &
                k=1, size(s%key))]
            blank%key = pack(s%key, s%calls > 1 .and. s%length >= long)
            blank%length = pack(s%length, s%calls > 1 .and. s%length >= long)
            blank%calls = 0*blank%length
            blank%long_loops = s%long_loops
            blank%counting = .false.
            s = blank
            call flatten_instance(s)
            ! A procedure within a part has fewer calls than before.
            if (all(s%calls > 1)) exit
        end do
        ok = s%ok
        message = s%message
        if (.not. ok) return
        parts = [s%parts, s%f]
    end subroutine flatten_program

    subroutine start(s, p, instance)
        type(state_t), intent(out) :: s
        type(program_t), intent(in) :: p
        type(instance_t), intent(in) :: instance

        s%p = p
        s%instance = instance
        s%message = ''
        if (.not. allocated(s%instance%bind)) allocate (s%instance%bind(0))
        if (.not. allocated(s%instance%uniform)) allocate (s%instance%uniform(0))
        if (.not. allocated(s%instance%kinds)) allocate (s%instance%kinds(0))
        if (.not. allocated(s%instance%external)) allocate (s%instance%external(0))
        call start_code(s, chars(instance%name))
    end subroutine start

    !> Empty code with the constants of the program in scope.
    subroutine start_code(s, name)
        type(state_t), intent(inout) :: s
        character(*), intent(in) :: name
        type(flat_t) :: f
        integer :: k

        allocate (f%call(0), f%spline(0), f%args(0), f%array(0))
        f%name = name
        allocate (f%source(size(s%p%procedures)))
        do k = 1, size(f%source)
            f%source(k) = str(s%p%procedures(k)%name)
        end do
        f%out_of_line = s%instance%out_of_line
        s%f = f
        s%here = new_block(s%f, 0, .false.)
        if (allocated(s%global%names)) deallocate (s%global%names)
        allocate (s%global%names(0))
        do k = 1, size(s%p%constants)
            if (.not. s%ok) exit
            if (is_kind_name(s%p%constants(k))) cycle
            call declare_constant(s, s%global, s%p%constants(k))
        end do
    end subroutine start_code

    subroutine flatten_instance(s)
        type(state_t), intent(inout) :: s
        type(scope_t) :: scope
        integer :: proc, k, arg

        allocate (scope%names(0))
        proc = procedure_index(s, chars(s%instance%procedure))
        if (proc == 0) call fail(s, 0, 'no procedure "'//chars(s%instance%procedure)//'"')
        if (s%ok) then
            associate (q => s%p%procedures(proc))
                do k = 1, size(q%decls)
                    if (s%ok .and. q%decls(k)%parameter) &
                        call declare_constant(s, scope, q%decls(k))
                end do
                do arg = 1, size(q%args)
                    if (s%ok) call declare_argument(s, scope, q, chars(q%args(arg)))
                end do
                s%f%origin = proc
                call declare_locals(s, scope, q)
                call run(s, scope, q%body)
            end associate
        end if
        if (.not. s%ok) return
        call remove_unused(s%f)
    end subroutine flatten_instance

    subroutine fail(s, node, text)
        type(state_t), intent(inout) :: s
        integer, intent(in) :: node
        character(*), intent(in) :: text

        if (.not. s%ok) return
        s%ok = .false.
        s%message = 'kernel program: '//text
        if (node > 0) s%message = 'kernel program, line '// &
            chars(str(s%p%nodes(node)%line))//': '//text
    end subroutine fail

    integer function procedure_index(s, name) result(k)
        type(state_t), intent(in) :: s
        character(*), intent(in) :: name

        do k = size(s%p%procedures), 1, -1
            if (s%p%procedures(k)%name == name) return
        end do
    end function procedure_index

    ! ----------------------------------------------------------------------- types --

    !> wp = sp and the like name a kind.
    logical function is_kind_name(d)
        type(decl_t), intent(in) :: d

        is_kind_name = d%name == 'sp' .or. d%name == 'dp' .or. d%name == 'wp' .or. &
            d%name == 'i8'
    end function is_kind_name

    recursive integer function type_code(s, base, kind) result(ty)
        type(state_t), intent(inout) :: s
        character(*), intent(in) :: base, kind
        integer :: k, eq
        character(:), allocatable :: text

        ty = TY_NONE
        do k = 1, size(s%instance%kinds)
            text = chars(s%instance%kinds(k))
            eq = index(text, '=')
            if (text(:eq - 1) == kind) then
                ty = type_code(s, base, text(eq + 1:))
                return
            end if
        end do
        select case (trim(base)//' '//trim(kind))
        case ('real ', 'real sp', 'real real32', 'real c_float')
            ty = TY_SP
        case ('real dp', 'real real64', 'real c_double')
            ty = TY_DP
        case ('integer ', 'integer int32', 'integer c_int')
            ty = TY_I4
        case ('integer i8', 'integer int64', 'integer c_int64_t')
            ty = TY_I8
        case ('logical ', 'logical c_bool', 'logical int32')
            ty = TY_BOOL
        case default
            do k = 1, size(s%p%constants)
                associate (c => s%p%constants(k))
                    if (c%name /= kind .or. c%init == 0) cycle
                    if (s%p%nodes(c%init)%what == N_NAME) &
                        ty = type_code(s, base, s%p%nodes(c%init)%name)
                end associate
            end do
            if (ty == TY_NONE) call fail(s, 0, 'unknown type '//base//'('//kind//')')
        end select
    end function type_code

    !> Entity of a declaration without its elements.
    recursive type(entity_t) function shaped(s, scope, d) result(e)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        type(decl_t), intent(in) :: d
        integer :: node, low, high

        e%name = d%name
        e%type = ''
        e%table = d%table
        if (d%base == 'real' .or. d%base == 'integer' .or. d%base == 'logical') then
            e%ty = type_code(s, d%base, d%kind)
        else
            e%type = d%base
        end if
        if (d%table) return
        node = d%shape
        do while (node > 0 .and. s%ok)
            if (e%rank == MAX_RANK) then
                call fail(s, node, 'arrays have up to three dimensions')
                return
            end if
            e%rank = e%rank + 1
            low = 1
            if (s%p%nodes(node)%what == N_RANGE) then
                if (s%p%nodes(node)%a == 0 .or. s%p%nodes(node)%b == 0) then
                    call fail(s, node, 'arrays need constant bounds')
                    return
                end if
                low = constant_integer(s, scope, s%p%nodes(node)%a)
                high = constant_integer(s, scope, s%p%nodes(node)%b)
            else
                high = constant_integer(s, scope, node)
            end if
            e%low(e%rank) = low
            e%extent(e%rank) = max(0, high - low + 1)
            node = s%p%nodes(node)%next
        end do
    end function shaped

    subroutine declare(scope, e)
        type(scope_t), intent(inout) :: scope
        type(entity_t), intent(in) :: e

        scope%names = [scope%names, e]
    end subroutine declare

    subroutine declare_constant(s, scope, d)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(inout) :: scope
        type(decl_t), intent(in) :: d
        type(entity_t) :: e
        type(value_t) :: v
        integer :: k

        e = shaped(s, scope, d)
        if (.not. s%ok) return
        v = evaluate(s, scope, d%init)
        if (.not. s%ok) return
        allocate (e%elem(product(e%extent)))
        do k = 1, size(e%elem)
            e%elem(k) = cast_expr(s%f, element(v, k), e%ty)
            if (.not. is_constant(s%f, e%elem(k))) then
                call fail(s, d%init, 'the value of "'//d%name//'" is not constant')
                return
            end if
        end do
        call declare(scope, e)
    end subroutine declare_constant

    !> An argument of the instance: a constant if bound, else storage of the caller.
    subroutine declare_argument(s, scope, q, name)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(inout) :: scope
        type(procedure_t), intent(in) :: q
        character(*), intent(in) :: name
        type(entity_t) :: e
        type(argument_t) :: a
        character(:), allocatable :: text
        integer :: k, d, eq, number, status

        d = declaration(q, name)
        if (d == 0) then
            call fail(s, 0, 'argument "'//name//'" of '//q%name//' is not declared')
            return
        end if
        e = shaped(s, scope, q%decls(d))
        if (.not. s%ok) return
        do k = 1, size(s%instance%bind)
            text = chars(s%instance%bind(k))
            eq = index(text, '=')
            if (text(:eq - 1) /= name) cycle
            read (text(eq + 1:), *, iostat=status) number
            if (status /= 0) then
                call fail(s, 0, 'bad value in "'//text//'"')
                return
            end if
            if (e%ty == TY_BOOL) then
                e%elem = [bool_literal(s%f, number /= 0)]
            else
                e%elem = [int_literal(s%f, int(number, int64), e%ty)]
            end if
            call declare(scope, e)
            return
        end do
        a%name = name
        a%type = e%type
        a%ty = e%ty
        a%written = q%decls(d)%intent /= 'in'
        do k = 1, size(s%instance%uniform)
            if (chars(s%instance%uniform(k)) == name) a%uniform = .true.
        end do
        s%f%args = [s%f%args, a]
        if (len(e%type) > 0) then
            call fill_members(s, e, size(s%f%args))
        else
            call fill_storage(s, e, name, '', size(s%f%args))
        end if
        call declare(scope, e)
    end subroutine declare_argument

    pure integer function declaration(q, name) result(d)
        type(procedure_t), intent(in) :: q
        character(*), intent(in) :: name

        do d = size(q%decls), 1, -1
            if (q%decls(d)%name == name) return
        end do
    end function declaration

    subroutine fill_members(s, e, arg)
        type(state_t), intent(inout) :: s
        type(entity_t), intent(inout) :: e
        integer, intent(in) :: arg
        integer :: t, k

        do t = 1, size(s%p%types)
            if (s%p%types(t)%name == e%type) exit
        end do
        if (t > size(s%p%types)) then
            call fail(s, 0, 'unknown type "'//e%type//'"')
            return
        end if
        allocate (e%member(size(s%p%types(t)%members)))
        do k = 1, size(e%member)
            e%member(k) = shaped(s, s%global, s%p%types(t)%members(k))
            if (.not. s%ok) return
            if (len(e%member(k)%type) > 0) then
                call fail(s, 0, 'nested derived types are not supported')
                return
            end if
            call fill_storage(s, e%member(k), e%name//'_'//e%member(k)%name, &
                e%member(k)%name, arg)
        end do
    end subroutine fill_members

    !> New scalars for the elements of e, of argument `arg` or local if that is 0.
    subroutine fill_storage(s, e, base, member, arg)
        type(state_t), intent(inout) :: s
        type(entity_t), intent(inout) :: e
        character(*), intent(in) :: base, member
        integer, intent(in) :: arg
        integer :: k, v, class, at(MAX_RANK)

        class = merge(V_ARGUMENT, V_LOCAL, arg > 0)
        if (e%table) class = V_TABLE
        if (allocated(e%elem)) deallocate (e%elem)
        allocate (e%elem(product(e%extent)))
        do k = 1, size(e%elem)
            at(1) = modulo(k - 1, e%extent(1))
            at(2) = modulo((k - 1)/e%extent(1), e%extent(2))
            at(3) = (k - 1)/(e%extent(1)*e%extent(2))
            v = new_var(s%f, element_name(base, e, at), e%ty, class)
            associate (x => s%f%var(v))
                x%arg = arg
                x%member = member
                x%rank = e%rank
                if (e%rank > 0) x%element = k
                x%subscript = at + e%low
            end associate
            if (class == V_TABLE) then
                e%elem(k) = v
            else
                e%elem(k) = var_expr(s%f, v)
            end if
        end do
    end subroutine fill_storage

    function element_name(base, e, at) result(name)
        character(*), intent(in) :: base
        type(entity_t), intent(in) :: e
        integer, intent(in) :: at(:)
        character(:), allocatable :: name
        integer :: k, i

        name = base
        do k = 1, e%rank
            i = at(k) + e%low(k)
            if (i < 0) then
                name = name//'_m'//chars(str(-i))
            else
                name = name//'_'//chars(str(i))
            end if
        end do
    end function element_name

    subroutine declare_locals(s, scope, q)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(inout) :: scope
        type(procedure_t), intent(in) :: q
        type(entity_t) :: e
        integer :: k, j
        logical :: dummy

        do k = 1, size(q%decls)
            if (.not. s%ok) return
            if (q%decls(k)%parameter) cycle
            dummy = .false.
            do j = 1, size(q%args)
                if (chars(q%args(j)) == q%decls(k)%name) dummy = .true.
            end do
            if (dummy) cycle
            e = shaped(s, scope, q%decls(k))
            if (.not. s%ok) return
            if (len(e%type) > 0) then
                call fill_members(s, e, 0)
            else
                call fill_storage(s, e, e%name, '', 0)
            end if
            call declare(scope, e)
        end do
    end subroutine declare_locals

    ! ----------------------------------------------------------------- expressions --

    integer function element(v, k)
        type(value_t), intent(in) :: v
        integer, intent(in) :: k

        element = v%elem(merge(1, k, v%rank == 0))
    end function element

    integer function lookup(scope, name) result(k)
        type(scope_t), intent(in) :: scope
        character(*), intent(in) :: name

        do k = size(scope%names), 1, -1
            if (scope%names(k)%name == name) return
        end do
    end function lookup

    recursive integer function constant_integer(s, scope, node) result(i)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(value_t) :: v

        i = 0
        v = evaluate(s, scope, node)
        if (.not. s%ok) return
        if (s%f%expr(v%elem(1))%op /= OP_INT) then
            call fail(s, node, 'a constant integer is needed')
            return
        end if
        i = int(s%f%expr(v%elem(1))%ival)
    end function constant_integer

    !> The entity a name, a member or a section of them refers to. `whole` is false for an
    !> element. table_index is the position in a table, or 0.
    recursive subroutine refer(s, scope, node, e, table_index)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(entity_t), intent(out) :: e
        integer, intent(out) :: table_index
        type(entity_t) :: base
        type(value_t) :: v
        integer :: k

        table_index = 0
        associate (n => s%p%nodes(node))
            select case (n%what)
            case (N_NAME)
                k = lookup(scope, n%name)
                if (k > 0) then
                    e = scope%names(k)
                    return
                end if
                k = lookup(s%global, n%name)
                if (k > 0) then
                    e = s%global%names(k)
                    return
                end if
                call fail(s, node, 'unknown name "'//n%name//'"')
            case (N_MEMBER)
                call refer(s, scope, n%a, base, table_index)
                if (.not. s%ok) return
                if (.not. allocated(base%member)) then
                    call fail(s, node, 'no member "'//n%name//'"')
                    return
                end if
                do k = 1, size(base%member)
                    if (base%member(k)%name /= n%name) cycle
                    e = base%member(k)
                    return
                end do
                call fail(s, node, 'no member "'//n%name//'"')
            case (N_REF)
                call refer(s, scope, n%a, base, table_index)
                if (.not. s%ok) return
                if (base%table) then
                    v = evaluate(s, scope, n%b)
                    if (.not. s%ok) return
                    table_index = v%elem(1)
                    e = base
                else
                    call section(s, scope, node, base, e)
                end if
            case default
                call fail(s, node, 'a variable is needed')
            end select
        end associate
    end subroutine refer

    !> Element or section base(subscripts).
    recursive subroutine section(s, scope, node, base, e)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(entity_t), intent(in) :: base
        type(entity_t), intent(out) :: e
        integer :: first(MAX_RANK), count(MAX_RANK), sub, d, i, j, k, n
        logical :: kept(MAX_RANK)

        first = 1
        count = 1
        kept = .false.
        sub = s%p%nodes(node)%b
        d = 0
        do while (sub > 0)
            d = d + 1
            if (d > base%rank) exit
            if (s%p%nodes(sub)%what == N_RANGE) then
                kept(d) = .true.
                first(d) = 1
                n = base%extent(d)
                if (s%p%nodes(sub)%a > 0) first(d) = &
                    constant_integer(s, scope, s%p%nodes(sub)%a) - base%low(d) + 1
                if (s%p%nodes(sub)%b > 0) n = &
                    constant_integer(s, scope, s%p%nodes(sub)%b) - base%low(d) + 1
                count(d) = max(0, n - first(d) + 1)
            else
                first(d) = constant_integer(s, scope, sub) - base%low(d) + 1
            end if
            if (.not. s%ok) return
            if (first(d) < 1 .or. first(d) + count(d) - 1 > base%extent(d)) then
                call fail(s, node, 'subscript of "'//base%name//'" out of bounds')
                return
            end if
            sub = s%p%nodes(sub)%next
        end do
        if (d /= base%rank .or. sub > 0) then
            call fail(s, node, 'wrong number of subscripts for "'//base%name//'"')
            return
        end if
        e%name = base%name
        e%type = ''
        e%ty = base%ty
        do k = 1, MAX_RANK
            if (.not. kept(k)) cycle
            e%rank = e%rank + 1
            e%extent(e%rank) = count(k)
        end do
        allocate (e%elem(0))
        do k = first(3), first(3) + count(3) - 1
            do j = first(2), first(2) + count(2) - 1
                do i = first(1), first(1) + count(1) - 1
                    e%elem = [e%elem, base%elem(i + base%extent(1)*(j - 1 + &
                        base%extent(2)*(k - 1)))]
                end do
            end do
        end do
    end subroutine section

    recursive type(value_t) function evaluate(s, scope, node) result(v)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(entity_t) :: e
        type(value_t) :: x
        type(node_t) :: n
        integer :: index, kid, k, ty
        real(real64) :: number

        allocate (v%elem(0))
        if (.not. s%ok) return
        n = s%p%nodes(node)
        select case (n%what)
        case (N_INT)
            ty = TY_I4
            if (len(n%kind) > 0) ty = type_code(s, 'integer', n%kind)
            v = scalar(ty, int_literal(s%f, n%ival, ty))
        case (N_REAL)
            ty = type_code(s, 'real', merge('sp', 'dp', index_of(n%name, 'd') == 0))
            if (len(n%kind) > 0) ty = type_code(s, 'real', n%kind)
            read (n%name, *) number
            v = scalar(ty, real_literal(s%f, number, ty))
        case (N_LOGICAL)
            v = scalar(TY_BOOL, bool_literal(s%f, n%ival /= 0))
        case (N_NAME, N_MEMBER)
            call refer(s, scope, node, e, index)
            if (s%ok) v = value_of(s, node, e)
        case (N_REF)
            if (s%p%nodes(n%a)%what == N_NAME) then
                if (lookup(scope, s%p%nodes(n%a)%name) == 0 .and. &
                    lookup(s%global, s%p%nodes(n%a)%name) == 0) then
                    v = call_function(s, scope, node)
                    return
                end if
            end if
            call refer(s, scope, node, e, index)
            if (.not. s%ok) return
            if (index > 0) then
                v = scalar(e%ty, load_expr(s%f, e%elem(1), index))
            else
                v = value_of(s, node, e)
            end if
        case (N_ARRAY)
            kid = n%a
            do while (kid > 0)
                x = evaluate(s, scope, kid)
                if (.not. s%ok) return
                v%ty = common_type(v%ty, x%ty)
                v%elem = [v%elem, x%elem]
                kid = s%p%nodes(kid)%next
            end do
            v%rank = 1
            v%extent(1) = size(v%elem)
            do k = 1, size(v%elem)
                v%elem(k) = cast_expr(s%f, v%elem(k), v%ty)
            end do
        case (N_UNARY)
            x = evaluate(s, scope, n%a)
            if (.not. s%ok) return
            v = x
            do k = 1, size(x%elem)
                v%elem(k) = unary(s%f, merge(OP_NEG, OP_NOT, n%name == '-'), x%elem(k))
            end do
        case (N_BINARY)
            v = operation(s, node, n%name, evaluate(s, scope, n%a), &
                evaluate(s, scope, n%b))
        case default
            call fail(s, node, 'not an expression')
        end select
    end function evaluate

    pure integer function index_of(text, c)
        character(*), intent(in) :: text
        character, intent(in) :: c

        index_of = index(text, c)
    end function index_of

    type(value_t) function scalar(ty, e) result(v)
        integer, intent(in) :: ty, e

        v%ty = ty
        v%elem = [e]
    end function scalar

    type(value_t) function value_of(s, node, e) result(v)
        type(state_t), intent(inout) :: s
        integer, intent(in) :: node
        type(entity_t), intent(in) :: e

        allocate (v%elem(0))
        if (allocated(e%member) .or. e%table) then
            call fail(s, node, '"'//e%name//'" has no value')
            return
        end if
        v%ty = e%ty
        v%rank = e%rank
        v%extent = e%extent
        v%elem = e%elem
    end function value_of

    pure integer function common_type(a, b) result(ty)
        integer, intent(in) :: a, b

        if (a == TY_NONE .or. a == b) then
            ty = b
        else if (b == TY_NONE) then
            ty = a
        else if (is_real(a) .and. is_real(b)) then
            ty = TY_DP
        else if (is_real(a)) then
            ty = a
        else if (is_real(b)) then
            ty = b
        else
            ty = max(a, b)
        end if
    end function common_type

    !> a op b element by element, with a scalar repeated.
    type(value_t) function operation(s, node, name, a, b) result(v)
        type(state_t), intent(inout) :: s
        integer, intent(in) :: node
        character(*), intent(in) :: name
        type(value_t), intent(in) :: a, b
        integer :: op, ty, k, x, y

        allocate (v%elem(0))
        if (.not. s%ok) return
        if (name == '**') then
            v = power(s, node, a, b)
            return
        end if
        if (a%rank > 0 .and. b%rank > 0 .and. size(a%elem) /= size(b%elem)) then
            call fail(s, node, 'shapes of the operands differ')
            return
        end if
        select case (name)
        case ('+'); op = OP_ADD
        case ('-'); op = OP_SUB
        case ('*'); op = OP_MUL
        case ('/'); op = OP_DIV
        case ('<'); op = OP_LT
        case ('<='); op = OP_LE
        case ('>'); op = OP_GT
        case ('>='); op = OP_GE
        case ('==', '.eqv.'); op = OP_EQ
        case ('/=', '.neqv.'); op = OP_NE
        case ('.and.'); op = OP_AND
        case ('.or.'); op = OP_OR
        case ('min'); op = OP_MIN
        case ('max'); op = OP_MAX
        case default
            call fail(s, node, 'unknown operator "'//name//'"')
            return
        end select
        ty = common_type(a%ty, b%ty)
        v = a
        if (a%rank == 0) v = b
        do k = 1, size(v%elem)
            x = cast_expr(s%f, element(a, k), ty)
            y = cast_expr(s%f, element(b, k), ty)
            v%elem(k) = binary(s%f, op, x, y)
        end do
        v%ty = type_of_result(op, ty)
    end function operation

    type(value_t) function power(s, node, a, b) result(v)
        type(state_t), intent(inout) :: s
        integer, intent(in) :: node
        type(value_t), intent(in) :: a, b
        integer :: n, k, i, x

        allocate (v%elem(0))
        n = 0
        if (s%f%expr(b%elem(1))%op == OP_INT) n = int(s%f%expr(b%elem(1))%ival)
        if (n < 1) then
            call fail(s, node, 'powers take a positive constant integer')
            return
        end if
        v = a
        do k = 1, size(a%elem)
            x = held(s, a%elem(k))
            v%elem(k) = x
            do i = 2, n
                v%elem(k) = binary(s%f, OP_MUL, v%elem(k), x)
            end do
        end do
    end function power

    !> The expression, or a new variable with its value if it would be computed twice.
    integer function held(s, e, name) result(id)
        type(state_t), intent(inout) :: s
        integer, intent(in) :: e
        character(*), intent(in), optional :: name
        integer :: var, unused

        id = e
        if (is_constant(s%f, e) .or. s%f%expr(e)%op == OP_VAR) return
        if (present(name)) then
            var = new_var(s%f, name, s%f%expr(e)%ty, V_LOCAL)
        else
            var = new_var(s%f, 'held', s%f%expr(e)%ty, V_LOCAL)
        end if
        unused = new_stmt(s%f, s%here, S_SET, var=var, e=e)
        id = var_expr(s%f, var)
    end function held

    !> Intrinsic functions and functions of the program.
    recursive type(value_t) function call_function(s, scope, node) result(v)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(value_t) :: a(4), t
        character(:), allocatable :: name
        integer :: n, kid, k, ty, proc
        type(entity_t) :: result

        allocate (v%elem(0))
        name = s%p%nodes(s%p%nodes(node)%a)%name
        proc = procedure_index(s, name)
        if (proc > 0) then
            call inline(s, scope, proc, s%p%nodes(node)%b, node, result)
            if (s%ok) v = value_of(s, node, result)
            return
        end if
        ty = TY_NONE
        n = 0
        kid = s%p%nodes(node)%b
        do while (kid > 0)
            n = n + 1
            if (n > size(a)) then
                call fail(s, node, 'too many arguments')
                return
            end if
            if (n == 2 .and. (name == 'real' .or. name == 'int')) then
                k = kid
                if (s%p%nodes(k)%what == N_KEYWORD) k = s%p%nodes(k)%a
                ty = type_code(s, merge('real   ', 'integer', name == 'real'), &
                    s%p%nodes(k)%name)
            else
                a(n) = evaluate(s, scope, kid)
            end if
            if (.not. s%ok) return
            kid = s%p%nodes(kid)%next
        end do
        if (n == 0) then
            call fail(s, node, 'unknown function "'//name//'"')
            return
        end if
        v = a(1)
        select case (name)
        case ('real')
            if (ty == TY_NONE) ty = TY_SP
            call convert(v, ty)
        case ('int')
            if (ty == TY_NONE) ty = TY_I4
            call convert(v, ty)
        case ('floor')
            ! A whole number of the type of the argument, for real(floor(x), kind).
            do k = 1, size(v%elem)
                v%elem(k) = held(s, v%elem(k))
            end do
            call each(OP_FLOOR)
        case ('aint')
            call each(OP_AINT)
        case ('abs')
            call each(OP_ABS)
        case ('sqrt')
            call each(OP_SQRT)
        case ('transfer')
            call each(merge(OP_BITS, OP_FROM_BITS, is_real(v%ty)))
            v%ty = s%f%expr(v%elem(1))%ty
        case ('min', 'max')
            do k = 2, n
                v = operation(s, node, name, v, a(k))
            end do
        case ('iand', 'ior', 'ieor', 'shiftl', 'shiftr')
            do k = 1, size(v%elem)
                v%elem(k) = new_expr(s%f, bit_operation(name), v%ty, v%elem(k), &
                    cast_expr(s%f, element(a(2), k), merge(TY_I4, v%ty, name(1:1) == 's')))
            end do
        case ('merge')
            t = a(1)
            if (t%rank == 0) t = a(2)
            if (t%rank == 0) t = a(3)
            v = t
            v%ty = common_type(a(1)%ty, a(2)%ty)
            do k = 1, size(v%elem)
                v%elem(k) = select_expr(s%f, element(a(3), k), &
                    cast_expr(s%f, element(a(1), k), v%ty), &
                    cast_expr(s%f, element(a(2), k), v%ty))
            end do
        case ('sum', 'maxval', 'minval')
            v = folded(merge('+  ', name(1:3), name == 'sum'), a(1))
        case ('dot_product')
            v = folded('+', operation(s, node, '*', a(1), a(2)))
        case ('any')
            v = folded('.or.', a(1))
        case ('all')
            v = folded('.and.', a(1))
        case default
            call fail(s, node, 'unknown function "'//name//'"')
        end select

    contains

        subroutine each(op)
            integer, intent(in) :: op
            integer :: i

            do i = 1, size(v%elem)
                v%elem(i) = unary(s%f, op, v%elem(i))
            end do
        end subroutine each

        subroutine convert(x, to)
            type(value_t), intent(inout) :: x
            integer, intent(in) :: to
            integer :: i

            do i = 1, size(x%elem)
                x%elem(i) = cast_expr(s%f, x%elem(i), to)
            end do
            x%ty = to
        end subroutine convert

        type(value_t) function folded(op, x) result(total)
            character(*), intent(in) :: op
            type(value_t), intent(in) :: x
            integer :: i

            total = scalar(x%ty, x%elem(1))
            do i = 2, size(x%elem)
                total = operation(s, node, trim(op), total, scalar(x%ty, x%elem(i)))
            end do
        end function folded

    end function call_function

    pure integer function bit_operation(name) result(op)
        character(*), intent(in) :: name

        select case (name)
        case ('iand'); op = OP_IAND
        case ('ior'); op = OP_IOR
        case ('ieor'); op = OP_IEOR
        case ('shiftl'); op = OP_SHIFTL
        case default; op = OP_SHIFTR
        end select
    end function bit_operation

    ! ------------------------------------------------------------------ statements --

    recursive subroutine run(s, scope, first)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(inout) :: scope
        integer, intent(in) :: first
        type(entity_t) :: nothing
        type(value_t) :: cond
        type(node_t) :: n
        integer :: node, unused, outer, then_block, else_block, proc

        node = first
        do while (node > 0 .and. s%ok)
            n = s%p%nodes(node)
            select case (n%what)
            case (N_ASSIGN)
                call assign(s, scope, node)
            case (N_CALL)
                proc = procedure_index(s, n%name)
                if (len(external_name(s, n%name)) > 0) then
                    call external_call(s, scope, proc, node)
                else if (proc > 0) then
                    call inline(s, scope, proc, n%a, node, nothing)
                else if (n%name == 'bspline_sums') then
                    call spline(s, scope, node)
                else
                    call fail(s, node, 'unknown subroutine "'//n%name//'"')
                end if
            case (N_IF)
                cond = evaluate(s, scope, n%a)
                if (.not. s%ok) return
                if (cond%ty /= TY_BOOL .or. cond%rank > 0) then
                    call fail(s, node, 'a condition is a logical scalar')
                    return
                end if
                if (is_constant(s%f, cond%elem(1))) then
                    call run(s, scope, merge(n%b, n%c, &
                        s%f%expr(cond%elem(1))%ival /= 0))
                else
                    ! The branches may change what the condition reads.
                    cond%elem(1) = held(s, cond%elem(1))
                    outer = s%here
                    then_block = new_block(s%f, outer, .false.)
                    s%here = then_block
                    call run(s, scope, n%b)
                    else_block = 0
                    if (n%c > 0) then
                        else_block = new_block(s%f, outer, .false.)
                        s%here = else_block
                        call run(s, scope, n%c)
                    end if
                    s%here = outer
                    unused = new_stmt(s%f, outer, S_IF, e=cond%elem(1), b1=then_block, &
                        b2=else_block)
                end if
            case (N_DO, N_WHILE)
                call loop(s, scope, node)
            case (N_EXIT)
                unused = new_stmt(s%f, s%here, S_EXIT)
            end select
            node = n%next
        end do
    end subroutine run

    !> The instance that a call of `name` goes to, empty if the call is inlined.
    function external_name(s, name) result(text)
        type(state_t), intent(in) :: s
        character(*), intent(in) :: name
        character(:), allocatable :: text
        integer :: k

        do k = 1, size(s%instance%external)
            text = chars(s%instance%external(k))
            if (text(:index(text, '=') - 1) /= name) cycle
            text = text(index(text, '=') + 1:)
            return
        end do
        text = ''
    end function external_name

    recursive subroutine external_call(s, scope, proc, node)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: proc, node
        type(call_t) :: c
        type(entity_t) :: actual
        integer :: kid, position, index, d, whole, var, unused

        if (proc == 0) then
            call fail(s, node, 'unknown subroutine "'//s%p%nodes(node)%name//'"')
            return
        end if
        allocate (c%whole(0), c%scalar(0), c%read(0), c%written(0), &
                c%kept(0))
        c%name = external_name(s, s%p%nodes(node)%name)
        kid = s%p%nodes(node)%a
        position = 0
        do while (kid > 0)
            position = position + 1
            if (.not. is_designator(s, scope, kid)) then
                call fail(s, node, 'an external call takes variables in order')
                return
            end if
            call refer(s, scope, kid, actual, index)
            if (.not. s%ok) return
            kid = s%p%nodes(kid)%next
            whole = 0
            var = 0
            if (allocated(actual%member)) then
                do whole = size(s%f%args), 1, -1
                    if (s%f%args(whole)%name == actual%name) exit
                end do
                if (whole == 0) then
                    call fail(s, node, '"'//actual%name//'" is not an argument')
                    return
                end if
            else if (actual%rank > 0 .or. index > 0) then
                call fail(s, node, 'an external call takes scalars and derived types')
                return
            else if (is_constant(s%f, actual%elem(1))) then
                cycle
            else
                var = s%f%expr(actual%elem(1))%var
            end if
            d = declaration(s%p%procedures(proc), &
                chars(s%p%procedures(proc)%args(position)))
            c%whole = [c%whole, whole]
            c%scalar = [c%scalar, var]
            c%read = [c%read, s%p%procedures(proc)%decls(d)%intent /= 'out']
            c%written = [c%written, s%p%procedures(proc)%decls(d)%intent /= 'in']
            c%kept = c%read
        end do
        s%f%call = [s%f%call, c]
        unused = new_stmt(s%f, s%here, S_CALL, var=size(s%f%call))
    end subroutine external_call

    recursive subroutine assign(s, scope, node)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(entity_t) :: to
        type(value_t) :: v
        integer :: index, k, var, unused
        logical :: reads

        v = evaluate(s, scope, s%p%nodes(node)%b)
        if (.not. s%ok) return
        call refer(s, scope, s%p%nodes(node)%a, to, index)
        if (.not. s%ok) return
        if (index > 0 .or. allocated(to%member)) then
            call fail(s, node, 'tables and derived types cannot be assigned')
            return
        end if
        if (v%rank > 0 .and. size(v%elem) /= size(to%elem)) then
            call fail(s, node, 'shapes of the two sides differ')
            return
        end if
        if (to%rank == 0 .and. v%rank > 0) then
            call fail(s, node, 'an array cannot be assigned to a scalar')
            return
        end if
        ! The right-hand side is evaluated in full before the first element changes.
        reads = .false.
        if (size(to%elem) > 1) then
            do k = 1, size(v%elem)
                call check(variables_read(s%f, v%elem(k)))
            end do
        end if
        if (reads) then
            do k = 1, size(v%elem)
                if (is_constant(s%f, v%elem(k))) cycle
                var = new_var(s%f, 'copy', s%f%expr(v%elem(k))%ty, V_LOCAL)
                unused = new_stmt(s%f, s%here, S_SET, var=var, e=v%elem(k))
                v%elem(k) = var_expr(s%f, var)
            end do
        end if
        do k = 1, size(to%elem)
            if (s%f%expr(to%elem(k))%op /= OP_VAR) then
                call fail(s, node, '"'//to%name//'" cannot be assigned')
                return
            end if
            unused = new_stmt(s%f, s%here, S_SET, var=s%f%expr(to%elem(k))%var, &
                e=cast_expr(s%f, element(v, k), to%ty))
        end do

    contains

        impure elemental subroutine check(var)
            integer, intent(in) :: var
            integer :: i

            do i = 1, size(to%elem)
                if (s%f%expr(to%elem(i))%var == var) reads = .true.
            end do
        end subroutine check

    end subroutine assign

    recursive logical function has_exit(s, first) result(found)
        type(state_t), intent(in) :: s
        integer, intent(in) :: first
        integer :: node

        found = .false.
        node = first
        do while (node > 0 .and. .not. found)
            associate (n => s%p%nodes(node))
                if (n%what == N_EXIT) found = .true.
                if (n%what == N_IF) found = has_exit(s, n%b) .or. has_exit(s, n%c)
                node = n%next
            end associate
        end do
    end function has_exit

    !> Whether the list of nodes has the counter `name` in a subscript, an argument or a
    !> bound, where its value has to be known. With `inside` any use counts.
    recursive logical function fixes(s, first, name, inside) result(found)
        type(state_t), intent(in) :: s
        integer, intent(in) :: first
        character(*), intent(in) :: name
        logical, intent(in) :: inside
        integer :: node
        logical :: within, computed

        found = .false.
        node = first
        do while (node > 0 .and. .not. found)
            associate (n => s%p%nodes(node))
                if (n%what == N_NAME) found = inside .and. n%name == name
                computed = .false.
                if (n%what == N_REF) computed = any(s%p%nodes(n%a)%name == PLAIN)
                within = inside .or. (n%what == N_REF .and. .not. computed) .or. &
                    n%what == N_CALL .or. n%what == N_DO
                if (.not. found) found = fixes(s, n%a, name, within)
                if (.not. found) found = fixes(s, n%b, name, within)
                if (.not. found) found = fixes(s, n%c, name, inside)
                node = n%next
            end associate
        end do
    end function fixes

    !> A loop over constant bounds without EXIT becomes one copy of its body per turn,
    !> unless the body is long and works with a counter that varies.
    recursive subroutine loop(s, scope, node)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(inout) :: scope
        integer, intent(in) :: node
        type(scope_t) :: inner
        type(entity_t) :: counter
        type(value_t) :: lo, hi, cond
        type(node_t) :: n
        integer :: i, body, outer, var, unused, leave, start
        logical :: unrolled

        n = s%p%nodes(node)
        outer = s%here
        if (n%what == N_WHILE) then
            body = new_block(s%f, outer, .true.)
            s%here = body
            cond = evaluate(s, scope, n%a)
            if (.not. s%ok) return
            leave = new_block(s%f, body, .false.)
            unused = new_stmt(s%f, leave, S_EXIT)
            unused = new_stmt(s%f, body, S_IF, e=unary(s%f, OP_NOT, cond%elem(1)), &
                b1=leave)
            call run(s, scope, n%c)
            s%here = outer
            unused = new_stmt(s%f, outer, S_LOOP, b1=body)
            return
        end if
        lo = evaluate(s, scope, n%a)
        hi = evaluate(s, scope, n%b)
        if (.not. s%ok) return
        inner = scope
        counter%name = n%name
        counter%type = ''
        counter%ty = TY_I4
        unrolled = is_constant(s%f, lo%elem(1)) .and. is_constant(s%f, hi%elem(1)) .and. &
            .not. has_exit(s, n%c) .and. .not. any(s%long_loops == node)
        if (unrolled) then
            start = s%f%n_stmt
            do i = int(s%f%expr(lo%elem(1))%ival), int(s%f%expr(hi%elem(1))%ival)
                counter%elem = [int_literal(s%f, int(i, int64), TY_I4)]
                inner = scope
                call declare(inner, counter)
                call run(s, inner, n%c)
                if (.not. s%ok) return
                if (s%counting .and. s%f%n_stmt - start >= LONG_BODY .and. &
                    .not. fixes(s, n%c, n%name, .false.)) then
                    s%long_loops = [s%long_loops, node]
                    return
                end if
            end do
        else
            var = new_var(s%f, n%name, TY_I4, V_COUNTER)
            counter%elem = [var_expr(s%f, var)]
            call declare(inner, counter)
            body = new_block(s%f, outer, .true.)
            s%here = body
            call run(s, inner, n%c)
            s%here = outer
            unused = new_stmt(s%f, outer, S_LOOP, var=var, e=lo%elem(1), e2=hi%elem(1), &
                b1=body)
        end if
    end subroutine loop

    !> Body of procedure `proc` in place of a call. Variables are passed by reference,
    !> other expressions through a new variable.
    recursive subroutine inline(s, scope, proc, first, node, result)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: proc, first, node
        type(entity_t), intent(out) :: result
        type(scope_t) :: inner
        type(entity_t) :: actual, dummy
        type(procedure_t) :: q
        type(value_t) :: v
        integer :: kid, k, d, position, index, source, i, start, from, outer
        logical :: by_reference
        type(binding_t) :: bound
        character(:), allocatable :: key

        q = s%p%procedures(proc)
        inner%depth = scope%depth + 1
        if (inner%depth > 50) then
            call fail(s, node, 'recursion through "'//q%name//'"')
            return
        end if
        allocate (inner%names(0))
        ! Constants of the instance reach the bounds of dummies in any order.
        do k = 1, size(q%decls)
            if (q%decls(k)%parameter) call declare_constant(s, inner, q%decls(k))
        end do
        kid = first
        position = 0
        do while (kid > 0 .and. s%ok)
            source = kid
            if (s%p%nodes(kid)%what == N_KEYWORD) then
                source = s%p%nodes(kid)%a
                do k = size(q%args), 1, -1
                    if (chars(q%args(k)) == s%p%nodes(kid)%name) exit
                end do
            else
                position = position + 1
                k = merge(position, 0, position <= size(q%args))
            end if
            if (k == 0) then
                call fail(s, node, 'arguments do not fit those of "'//q%name//'"')
                return
            end if
            if (lookup(inner, chars(q%args(k))) > 0) then
                call fail(s, node, 'argument "'//chars(q%args(k))//'" given twice')
                return
            end if
            d = declaration(q, chars(q%args(k)))
            if (d == 0) then
                call fail(s, node, 'undeclared argument of "'//q%name//'"')
                return
            end if
            dummy = shaped(s, inner, q%decls(d))
            if (.not. s%ok) return
            by_reference = is_designator(s, scope, source)
            if (by_reference) then
                call refer(s, scope, source, actual, index)
                if (.not. s%ok) return
                if (index > 0) by_reference = .false.
            end if
            if (by_reference .and. actual%ty == dummy%ty .and. &
                actual%type == dummy%type) then
                if (dummy%table .or. len(dummy%type) > 0) then
                    actual%name = dummy%name
                    call declare(inner, actual)
                    kid = s%p%nodes(kid)%next
                    cycle
                end if
                dummy%elem = actual%elem
            else
                if (q%decls(d)%intent /= 'in') then
                    call fail(s, node, 'argument "'//dummy%name//'" of "'//q%name// &
                        '" needs a variable of its type')
                    return
                end if
                v = evaluate(s, scope, source)
                if (.not. s%ok) return
                if (v%ty /= dummy%ty) then
                    call fail(s, node, 'type of argument "'//dummy%name//'" of "'// &
                        q%name//'" differs')
                    return
                end if
                dummy%elem = v%elem
                do i = 1, size(dummy%elem)
                    dummy%elem(i) = held(s, dummy%elem(i), dummy%name)
                end do
            end if
            if (size(dummy%elem) /= product(dummy%extent)) then
                call fail(s, node, 'shape of argument "'//dummy%name//'" of "'// &
                    q%name//'" differs')
                return
            end if
            call declare(inner, dummy)
            kid = s%p%nodes(kid)%next
        end do
        if (.not. s%ok) return
        do k = 1, size(q%args)
            if (lookup(inner, chars(q%args(k))) == 0) then
                call fail(s, node, 'argument "'//chars(q%args(k))//'" of "'//q%name// &
                    '" is missing')
                return
            end if
        end do
        outer = s%f%origin
        s%f%origin = proc
        if (.not. q%function) then
            key = leaf_key(s, inner, q)
            if (len(key) > 0 .and. s%counting) then
                start = s%f%n_stmt
                from = s%f%n_expr
                call declare_locals(s, inner, q)
                call run(s, inner, q%body)
                if (is_formula(s%f, start, from)) call count_call(s, key, &
                    s%f%n_stmt - start)
                s%f%origin = outer
                return
            end if
            if (len(key) > 0 .and. repeated(s, key)) then
                call call_leaf(s, inner, q, key)
                s%f%origin = outer
                return
            end if
            call bind_variables(s, inner, q, bound)
            if (bound%possible .and. s%counting) then
                start = s%f%n_stmt
                call declare_locals(s, inner, q)
                call run(s, inner, q%body)
                call count_call(s, bound%key, s%f%n_stmt - start)
                s%f%origin = outer
                return
            end if
            if (bound%possible .and. repeated(s, bound%key)) then
                call call_part(s, inner, q, bound)
                s%f%origin = outer
                return
            end if
        end if
        call declare_locals(s, inner, q)
        call run(s, inner, q%body)
        s%f%origin = outer
        if (.not. s%ok .or. .not. q%function) return
        result = inner%names(lookup(inner, q%result))
    end subroutine inline

    ! ----------------------------------------------------------------------- parts --

    !> The variables that a call passes. A derived type that is an argument of this
    !> instance goes on as a whole, everything else as scalars.
    subroutine bind_variables(s, inner, q, bound)
        type(state_t), intent(in) :: s
        type(scope_t), intent(in) :: inner
        type(procedure_t), intent(in) :: q
        type(binding_t), intent(out) :: bound
        integer :: k, i, d

        bound%key = q%name
        allocate (bound%actual(0), bound%whole(0))
        do k = 1, size(q%args)
            associate (e => inner%names(lookup(inner, chars(q%args(k)))))
                bound%key = bound%key//';'
                if (allocated(e%member)) then
                    d = whole_argument(s%f, e)
                    if (d > 0) then
                        bound%key = bound%key//'w'//s%f%args(d)%name
                        if (all(bound%whole /= d)) bound%whole = [bound%whole, d]
                        cycle
                    end if
                    do i = 1, size(e%member)
                        call add(e%member(i), .true.)
                    end do
                else
                    d = declaration(q, chars(q%args(k)))
                    call add(e, q%decls(d)%intent /= 'in')
                end if
            end associate
        end do

    contains

        subroutine add(e, written)
            type(entity_t), intent(in) :: e
            logical, intent(in) :: written
            integer :: j, at

            if (e%table) then
                bound%possible = .false.
                return
            end if
            do j = 1, size(e%elem)
                associate (x => s%f%expr(e%elem(j)))
                    if (is_constant(s%f, e%elem(j))) then
                        bound%key = bound%key//',c'//literal(x)
                        cycle
                    end if
                    if (x%op /= OP_VAR) then
                        bound%possible = .false.
                        return
                    end if
                    associate (v => s%f%var(x%var))
                        if (v%class == V_ARGUMENT) then
                            ! The part may have the whole argument as well.
                            if (written .and. len(s%f%args(v%arg)%type) > 0) &
                                bound%possible = .false.
                        end if
                    end associate
                    at = findloc(bound%actual, x%var, dim=1)
                    if (at == 0) then
                        bound%actual = [bound%actual, x%var]
                        at = size(bound%actual)
                    end if
                    bound%key = bound%key//',v'//chars(str(at))
                end associate
            end do
        end subroutine add

    end subroutine bind_variables

    function literal(x) result(text)
        type(expr_t), intent(in) :: x
        character(:), allocatable :: text
        character(80) :: line

        write (line, '(i0, a, i0, a, z16.16)') x%ty, '_', x%ival, '_', &
            transfer(x%rval, 0_int64)
        text = trim(line)
    end function literal

    !> The argument of the instance that a derived type is, or 0.
    pure integer function whole_argument(f, e) result(arg)
        type(flat_t), intent(in) :: f
        type(entity_t), intent(in) :: e
        integer :: var

        arg = 0
        if (size(e%member) == 0) return
        if (e%member(1)%table) then
            var = e%member(1)%elem(1)
        else
            var = f%expr(e%member(1)%elem(1))%var
        end if
        if (f%var(var)%class == V_ARGUMENT .or. f%var(var)%class == V_TABLE) &
            arg = f%var(var)%arg
        if (arg == 0) return
        if (len(f%args(arg)%type) == 0) arg = 0
    end function whole_argument

    subroutine count_call(s, key, length)
        type(state_t), intent(inout) :: s
        character(*), intent(in) :: key
        integer, intent(in) :: length
        integer :: k

        do k = 1, size(s%key)
            if (chars(s%key(k)) == key) then
                s%calls(k) = s%calls(k) + 1
                return
            end if
        end do
        s%key = [s%key, str(key)]
        s%calls = [s%calls, 1]
        s%length = [s%length, length]
    end subroutine count_call

    !> Whether the calls with this key go to a part.
    logical function repeated(s, key)
        type(state_t), intent(in) :: s
        character(*), intent(in) :: key
        integer :: k

        repeated = .false.
        do k = 1, size(s%key)
            if (chars(s%key(k)) == key) repeated = .true.
        end do
    end function repeated

    !> What tells one leaf from another, or nothing if the procedure q cannot be one here:
    !> it takes scalars and only sets its results.
    function leaf_key(s, inner, q) result(key)
        type(state_t), intent(in) :: s
        type(scope_t), intent(in) :: inner
        type(procedure_t), intent(in) :: q
        character(:), allocatable :: key
        character(:), allocatable :: intent
        type(entity_t) :: e
        integer :: k, results

        key = ''
        results = 0
        do k = 1, size(q%args)
            e = inner%names(lookup(inner, chars(q%args(k))))
            intent = q%decls(declaration(q, chars(q%args(k))))%intent
            if (allocated(e%member) .or. e%table) exit
            if (intent == 'out') then
                results = results + 1
            else
                if (intent /= 'in' .or. e%rank > 0) exit
                if (s%f%expr(e%elem(1))%op /= OP_VAR) exit
            end if
            key = key//chars(str(e%ty))
        end do
        key = LEAF//q%name//key
        if (results == 0 .or. k <= size(q%args)) key = ''
    end function leaf_key

    !> Whether the statements and expressions behind `start` and `from` only compute.
    pure logical function is_formula(f, start, from)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: start, from

        is_formula = all(f%stmt(start + 1:f%n_stmt)%what == S_SET) .and. &
            all(f%expr(from + 1:f%n_expr)%op /= OP_LOAD)
    end function is_formula

    !> Call the leaf for the procedure q. Its results go to arrays of their own first, so
    !> that nothing else is in them for the lanes that do not take part.
    recursive subroutine call_leaf(s, inner, q, key)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: inner
        type(procedure_t), intent(in) :: q
        character(*), intent(in) :: key
        type(call_t) :: c
        type(array_t) :: a
        integer :: k, j, var, unused, call_id

        call count_call(s, key, 0)
        do k = 1, size(s%part_key)
            if (chars(s%part_key(k)) == key) exit
        end do
        if (k > size(s%part_key)) call write_leaf(s, inner, q, key)
        if (.not. s%ok) return
        c%name = s%parts(k)%name
        c%leaf = .true.
        allocate (c%whole(0), c%scalar(0), c%read(0), c%written(0), &
                c%kept(0))
        do k = 1, size(q%args)
            associate (e => inner%names(lookup(inner, chars(q%args(k)))))
                if (q%decls(declaration(q, chars(q%args(k))))%intent == 'in') then
                    var = s%f%expr(e%elem(1))%var
                    if (shared_by_lanes(s%f, var)) then
                        var = new_var(s%f, 'copy', e%ty, V_LOCAL)
                        unused = new_stmt(s%f, s%here, S_SET, var=var, e=e%elem(1))
                    end if
                    c%scalar = [c%scalar, var]
                    c%written = [c%written, .false.]
                    cycle
                end if
                if (e%rank > 0) then
                    a%name = section_name(s%f, e)
                    a%length = size(e%elem)
                    a%ty = e%ty
                    s%f%array = [s%f%array, a]
                end if
                do j = 1, size(e%elem)
                    var = new_var(s%f, 'result', e%ty, V_LOCAL)
                    s%f%var(var)%element = j
                    if (e%rank > 0) s%f%var(var)%array = size(s%f%array)
                    c%scalar = [c%scalar, var]
                    c%written = [c%written, .true.]
                end do
            end associate
        end do
        c%whole = 0*c%scalar
        c%read = .not. c%written
        c%kept = c%read
        s%f%call = [s%f%call, c]
        call_id = size(s%f%call)
        unused = new_stmt(s%f, s%here, S_CALL, var=call_id)
        j = 0
        do k = 1, size(q%args)
            associate (e => inner%names(lookup(inner, chars(q%args(k)))))
                do var = 1, size(e%elem)
                    j = j + 1
                    if (c%written(j)) unused = new_stmt(s%f, s%here, S_SET, &
                        var=s%f%expr(e%elem(var))%var, e=var_expr(s%f, c%scalar(j)))
                end do
            end associate
        end do
    end subroutine call_leaf

    !> A name for the section w(:, 2, 1) of an array that a dummy stands for, as w_2_1.
    function section_name(f, e) result(name)
        type(flat_t), intent(in) :: f
        type(entity_t), intent(in) :: e
        character(:), allocatable :: name, unique
        integer :: k, copy

        name = e%name
        associate (v => f%var(f%expr(e%elem(1))%var))
            if (v%rank > 0) then
                name = v%name
                do k = v%rank, 1, -1
                    if (index(name, '_', back=.true.) == 0) exit
                    name = name(:index(name, '_', back=.true.) - 1)
                end do
                do k = 2, v%rank
                    name = name//'_'//chars(str(v%subscript(k)))
                end do
            end if
        end associate
        unique = name
        copy = 1
        do while (taken())
            copy = copy + 1
            unique = name//'_'//chars(str(copy))
        end do
        name = unique

    contains

        logical function taken()
            taken = .false.
            do k = 1, f%n_var
                if (f%var(k)%name == unique) taken = .true.
            end do
            do k = 1, size(f%array)
                if (f%array(k)%name == unique) taken = .true.
            end do
        end function taken

    end function section_name

    !> The procedure q for scalars, named after the kind of its first argument.
    recursive subroutine write_leaf(s, inner, q, key)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: inner
        type(procedure_t), intent(in) :: q
        character(*), intent(in) :: key
        type(state_t) :: t
        type(scope_t) :: scope
        type(entity_t) :: e
        type(argument_t) :: a
        character(3), parameter :: KINDS(TY_SP:TY_BOOL) = ['_sp', '_dp', '_i4', '_i8', '_l ']
        character(:), allocatable :: kind
        integer :: k

        t%p = s%p
        t%instance = s%instance
        t%message = ''
        t%key = s%key
        t%calls = s%calls
        t%length = s%length
        t%part_key = s%part_key
        t%parts = s%parts
        t%long_loops = s%long_loops
        t%counting = .false.
        e = inner%names(lookup(inner, chars(q%args(1))))
        kind = trim(KINDS(e%ty))
        ! The program may have the kind in the name already.
        if (index(q%name, kind, back=.true.) == max(1, len(q%name) - len(kind) + 1)) kind = ''
        call start_code(t, q%name//kind)
        t%f%leaf = .true.
        t%f%out_of_line = .false.
        t%f%origin = s%f%origin
        scope%depth = inner%depth
        allocate (scope%names(0))
        do k = 1, size(q%decls)
            if (q%decls(k)%parameter) call declare_constant(t, scope, q%decls(k))
        end do
        do k = 1, size(q%args)
            e = inner%names(lookup(inner, chars(q%args(k))))
            a%name = e%name
            a%type = ''
            a%ty = e%ty
            a%written = q%decls(declaration(q, e%name))%intent /= 'in'
            a%length = merge(size(e%elem), 0, e%rank > 0)
            a%origin = k
            t%f%args = [t%f%args, a]
            call fill_storage(t, e, e%name, '', k)
            call declare(scope, e)
        end do
        call declare_locals(t, scope, q)
        call run(t, scope, q%body)
        s%ok = t%ok
        s%message = t%message
        if (.not. s%ok) return
        call remove_unused(t%f)
        s%calls = t%calls
        s%parts = [t%parts, t%f]
        s%part_key = [t%part_key, str(key)]
    end subroutine write_leaf

    !> Call the part for the procedure q, and write it if this is the first call.
    recursive subroutine call_part(s, inner, q, bound)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: inner
        type(procedure_t), intent(in) :: q
        type(binding_t), intent(in) :: bound
        type(call_t) :: c
        integer :: k, arg, var, unused, n_whole

        call count_call(s, bound%key, 0)
        do k = 1, size(s%part_key)
            if (chars(s%part_key(k)) == bound%key) exit
        end do
        if (k > size(s%part_key)) call write_part(s, inner, q, bound)
        if (.not. s%ok) return
        do k = 1, size(s%part_key)
            if (chars(s%part_key(k)) == bound%key) exit
        end do
        associate (part => s%parts(k))
            c%name = part%name
            c%masked = .true.
            allocate (c%whole(0), c%scalar(0), c%read(0), c%written(0), &
                c%kept(0))
            n_whole = size(bound%whole)
            do arg = 2, size(part%args)
                c%read = [c%read, part%args(arg)%read]
                c%written = [c%written, part%args(arg)%written]
                c%kept = [c%kept, part%args(arg)%kept]
                if (part%args(arg)%origin <= n_whole) then
                    c%whole = [c%whole, bound%whole(part%args(arg)%origin)]
                    c%scalar = [c%scalar, 0]
                    if (part%args(arg)%written) &
                        s%f%args(bound%whole(part%args(arg)%origin))%written = .true.
                    cycle
                end if
                var = bound%actual(part%args(arg)%origin - n_whole)
                if (shared_by_lanes(s%f, var)) then
                    k = new_var(s%f, 'copy', (s%f%var(var)%ty), V_LOCAL)
                    unused = new_stmt(s%f, s%here, S_SET, var=k, e=var_expr(s%f, var))
                    var = k
                end if
                c%whole = [c%whole, 0]
                c%scalar = [c%scalar, var]
            end do
        end associate
        s%f%call = [s%f%call, c]
        unused = new_stmt(s%f, s%here, S_CALL, var=size(s%f%call))
    end subroutine call_part

    !> A counter or a member of an argument that the lanes share is no array over them.
    pure logical function shared_by_lanes(f, var)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: var

        shared_by_lanes = f%var(var)%class == V_COUNTER
        if (f%var(var)%class == V_ARGUMENT) shared_by_lanes = f%args(f%var(var)%arg)%uniform
    end function shared_by_lanes

    !> The procedure q as code of its own. Its first argument tells which lanes take part.
    recursive subroutine write_part(s, inner, q, bound)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: inner
        type(procedure_t), intent(in) :: q
        type(binding_t), intent(in) :: bound
        type(state_t) :: t
        type(scope_t) :: scope
        type(entity_t) :: e
        type(argument_t) :: a
        integer, allocatable :: scalars(:)
        integer :: k, i, on, body, unused, outer
        logical :: is_whole

        t%p = s%p
        t%instance = s%instance
        t%instance%out_of_line = .true.
        t%message = ''
        t%key = s%key
        t%calls = s%calls
        t%length = s%length
        t%part_key = s%part_key
        t%parts = s%parts
        t%long_loops = s%long_loops
        t%counting = .false.
        call start_code(t, chars(s%instance%name)//'_'//q%name//'_'// &
            chars(str(size(s%parts) + 1)))
        t%f%origin = s%f%origin
        scope%depth = inner%depth
        allocate (scope%names(0))

        a%name = 'on'
        a%type = ''
        a%ty = TY_BOOL
        t%f%args = [a]
        on = new_var(t%f, 'on', TY_BOOL, V_ARGUMENT)
        t%f%var(on)%arg = 1
        do k = 1, size(bound%whole)
            a = s%f%args(bound%whole(k))
            a%written = .false.
            a%origin = k
            t%f%args = [t%f%args, a]
        end do
        allocate (scalars(size(bound%actual)), source=0)
        do k = 1, size(inner%names)
            e = inner%names(k)
            is_whole = .false.
            if (allocated(e%member)) then
                i = whole_argument(s%f, e)
                is_whole = i > 0
                if (is_whole) then
                    i = 1 + findloc(bound%whole, i, dim=1)
                    deallocate (e%member)
                    call fill_members(t, e, i)
                else
                    do i = 1, size(e%member)
                        call translate(e%member(i), e%name//'_'//e%member(i)%name)
                    end do
                end if
            else
                call translate(e, e%name)
            end if
            call declare(scope, e)
        end do

        outer = t%here
        body = new_block(t%f, outer, .false.)
        t%here = body
        call declare_locals(t, scope, q)
        call run(t, scope, q%body)
        t%here = outer
        unused = new_stmt(t%f, outer, S_IF, e=var_expr(t%f, on), b1=body)
        s%ok = t%ok
        s%message = t%message
        if (.not. s%ok) return
        call remove_unused(t%f)
        call drop_arguments(t%f)
        call find_read(t%f)
        s%calls = t%calls
        s%parts = [t%parts, t%f]
        s%part_key = [t%part_key, str(bound%key)]

    contains

        !> Constants stay, and a variable becomes the argument for its number in `actual`.
        subroutine translate(x, base)
            type(entity_t), intent(inout) :: x
            character(*), intent(in) :: base
            integer :: j, at, id, number(MAX_RANK)

            do j = 1, size(x%elem)
                associate (from => s%f%expr(x%elem(j)))
                    if (is_constant(s%f, x%elem(j))) then
                        x%elem(j) = copy_expr(t%f, from)
                        cycle
                    end if
                    at = findloc(bound%actual, from%var, dim=1)
                    if (scalars(at) == 0) then
                        number(1) = modulo(j - 1, x%extent(1))
                        number(2) = modulo((j - 1)/x%extent(1), x%extent(2))
                        number(3) = (j - 1)/(x%extent(1)*x%extent(2))
                        id = new_var(t%f, element_name(base//'_', x, number), from%ty, &
                            V_ARGUMENT)
                        a%name = t%f%var(id)%name
                        a%type = ''
                        a%ty = from%ty
                        a%uniform = .false.
                        a%written = .false.
                        a%origin = size(bound%whole) + at
                        t%f%args = [t%f%args, a]
                        t%f%var(id)%arg = size(t%f%args)
                        scalars(at) = id
                    end if
                    x%elem(j) = var_expr(t%f, scalars(at))
                end associate
            end do
        end subroutine translate

    end subroutine write_part

    !> Leave out the arguments of a part that it does not use.
    subroutine drop_arguments(f)
        type(flat_t), intent(inout) :: f
        type(argument_t), allocatable :: args(:)
        integer :: place(size(f%args)), k
        logical :: used(size(f%args))

        call count_uses(f)
        used = .false.
        used(1) = .true.
        do k = 1, f%n_var
            associate (v => f%var(k))
                if (v%class /= V_ARGUMENT .and. v%class /= V_TABLE) cycle
                if (v%reads + v%sets > 0) used(v%arg) = .true.
                if (v%sets > 0) f%args(v%arg)%written = .true.
            end associate
        end do
        do k = 1, size(f%spline)
            used(f%var(f%spline(k)%table)%arg) = .true.
        end do
        do k = 1, size(f%call)
            used(pack(f%call(k)%whole, f%call(k)%whole > 0)) = .true.
        end do
        allocate (args(0))
        place = 0
        do k = 1, size(f%args)
            if (.not. used(k)) cycle
            args = [args, f%args(k)]
            place(k) = size(args)
        end do
        do k = 1, f%n_var
            if (f%var(k)%arg > 0) f%var(k)%arg = place(f%var(k)%arg)
        end do
        do k = 1, size(f%call)
            where (f%call(k)%whole > 0) f%call(k)%whole = place(max(1, f%call(k)%whole))
        end do
        call move_alloc(args, f%args)
    end subroutine drop_arguments

    !> Which scalar arguments the part f reads on some way before it sets them, and which
    !> it leaves alone on some way through its body.
    subroutine find_read(f)
        type(flat_t), intent(inout) :: f
        logical :: at_end(f%n_var), read(f%n_var), leaving(f%n_var)
        integer :: k

        at_end = .false.
        read = .false.
        leaving = .true.
        ! All of a part is one branch for the lanes that take part.
        associate (s => f%stmt(f%block(1)%stmts(1)))
            if (f%block(1)%n /= 1 .or. s%what /= S_IF) error stop 'find_read: no part'
            call follow(s%b1, at_end, leaving)
        end associate
        do k = 1, f%n_var
            associate (v => f%var(k))
                if (v%class /= V_ARGUMENT .or. v%arg == 0) cycle
                if (len(f%args(v%arg)%type) > 0) cycle
                f%args(v%arg)%read = read(k)
                f%args(v%arg)%kept = .not. at_end(k)
            end associate
        end do

    contains

        !> set has the variables that are set on every way to here, leaving those that are
        !> set at every exit of the loop around.
        recursive subroutine follow(b, set, leaving)
            integer, intent(in) :: b
            logical, intent(inout) :: set(:), leaving(:)
            logical :: first(size(set)), second(size(set))
            integer :: i, j, k, m

            if (b == 0) return
            do i = 1, f%block(b)%n
                associate (s => f%stmt(f%block(b)%stmts(i)))
                    call use_all(variables_read(f, s%e), set)
                    call use_all(variables_read(f, s%e2), set)
                    select case (s%what)
                    case (S_SET)
                        set(s%var) = .true.
                    case (S_IF)
                        first = set
                        second = set
                        call follow(s%b1, first, leaving)
                        call follow(s%b2, second, leaving)
                        set = first .and. second
                    case (S_LOOP)
                        first = set
                        second = .true.
                        call follow(s%b1, first, second)
                        if (s%var == 0) then
                            set = second
                        else if (has_turn(s)) then
                            set = first .and. second
                        end if
                    case (S_EXIT)
                        ! Nothing follows here.
                        leaving = leaving .and. set
                        set = .true.
                        return
                    case (S_SPLINE)
                        associate (p => f%spline(s%var))
                            call use_it(p%corner, set)
                            call use_it(p%stride2, set)
                            call use_it(p%stride3, set)
                            do j = 1, 3
                                do k = 1, p%orders
                                    do m = 1, p%n
                                        call use_it(p%w(m, k, j), set)
                                    end do
                                end do
                            end do
                            do k = 1, size(p%sums, 2)
                                set(p%sums(:, k)) = .true.
                            end do
                        end associate
                    case (S_CALL)
                        associate (c => f%call(s%var))
                            do j = 1, size(c%scalar)
                                if (c%whole(j) == 0 .and. c%read(j)) call use_it(c%scalar(j), set)
                            end do
                            do j = 1, size(c%scalar)
                                if (c%whole(j) == 0 .and. .not. c%kept(j)) &
                                    set(c%scalar(j)) = .true.
                            end do
                        end associate
                    end select
                end associate
            end do
        end subroutine follow

        pure logical function has_turn(s)
            type(stmt_t), intent(in) :: s

            has_turn = .false.
            if (f%expr(s%e)%op == OP_INT .and. f%expr(s%e2)%op == OP_INT) &
                has_turn = f%expr(s%e)%ival <= f%expr(s%e2)%ival
        end function has_turn

        subroutine use_all(vars, set)
            integer, intent(in) :: vars(:)
            logical, intent(in) :: set(:)
            integer :: i

            do i = 1, size(vars)
                call use_it(vars(i), set)
            end do
        end subroutine use_all

        subroutine use_it(var, set)
            integer, intent(in) :: var
            logical, intent(in) :: set(:)

            read(var) = read(var) .or. .not. set(var)
        end subroutine use_it

    end subroutine find_read

    !> Whether the node names a variable or a constant, not a function or a value.
    recursive logical function is_designator(s, scope, node) result(yes)
        type(state_t), intent(in) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node

        yes = .false.
        associate (n => s%p%nodes(node))
            select case (n%what)
            case (N_NAME)
                yes = lookup(scope, n%name) > 0 .or. lookup(s%global, n%name) > 0
            case (N_MEMBER, N_REF)
                yes = is_designator(s, scope, n%a)
            end select
        end associate
    end function is_designator

    !> call bspline_sums(nodes, corner, stride2, stride3, w, sums), see spline_t. The
    !> corner is the position in the table ahead of its first node.
    recursive subroutine spline(s, scope, node)
        type(state_t), intent(inout) :: s
        type(scope_t), intent(in) :: scope
        integer, intent(in) :: node
        type(spline_t) :: p
        type(entity_t) :: e(6)
        type(value_t) :: v
        integer :: kid, k, index, unused, var(6)

        kid = s%p%nodes(node)%a
        do k = 1, 6
            if (kid == 0) then
                call fail(s, node, 'bspline_sums has six arguments')
                return
            end if
            if (k >= 2 .and. k <= 4) then
                v = evaluate(s, scope, kid)
                if (.not. s%ok) return
                var(k) = new_var(s%f, 'corner', v%ty, V_LOCAL)
                unused = new_stmt(s%f, s%here, S_SET, var=var(k), e=v%elem(1))
            else
                call refer(s, scope, kid, e(k), index)
                if (.not. s%ok) return
            end if
            kid = s%p%nodes(kid)%next
        end do
        if (.not. e(1)%table .or. e(5)%rank /= 3 .or. e(5)%extent(3) /= 3 .or. &
            e(6)%rank /= 2) then
            call fail(s, node, 'bspline_sums takes a table, w(n, orders, 3) and '// &
                'sums(quantities, results)')
            return
        end if
        p%table = e(1)%elem(1)
        p%corner = var(2)
        p%stride2 = var(3)
        p%stride3 = var(4)
        p%n = e(5)%extent(1)
        p%orders = e(5)%extent(2)
        p%nq = e(6)%extent(1)
        p%results = e(6)%extent(2)
        if (p%results /= merge(10, 4, p%orders == 3) .or. p%orders < 2 .or. &
            p%orders > 3) then
            call fail(s, node, 'two orders give 4 and three give 10 results')
            return
        end if
        p%w = reshape(variables(s, e(5)%elem), [p%n, p%orders, 3])
        p%sums = reshape(variables(s, e(6)%elem), [p%nq, p%results])
        s%f%spline = [s%f%spline, p]
        unused = new_stmt(s%f, s%here, S_SPLINE, var=size(s%f%spline))
    end subroutine spline

    function variables(s, e) result(var)
        type(state_t), intent(in) :: s
        integer, intent(in) :: e(:)
        integer :: var(size(e)), k

        do k = 1, size(e)
            var(k) = s%f%expr(e(k))%var
        end do
    end function variables

end module fortgen_program_flatten

module fortgen_program_ir
    !! Straight typed code with structured control flow, for one point: scalar variables,
    !! assignments, IF, bounded loops with EXIT and sums of tensor-product B-splines.
    use, intrinsic :: iso_fortran_env, only: int64, real32, real64
    use fortgen_string, only: str, chars
    implicit none
    private

    public :: expr_t, var_t, stmt_t, block_t, spline_t, argument_t, &
        call_t, flat_t
    public :: new_expr, new_var, new_stmt, new_block, real_literal, int_literal, &
        bool_literal, binary, unary, select_expr, cast_expr, load_expr, var_expr, &
        is_constant, is_real, mark_uniform, remove_unused, block_weight, &
        for_each_var, operands, type_of_result

    integer, parameter, public :: TY_NONE = 0, TY_SP = 1, TY_DP = 2, TY_I4 = 3, &
        TY_I8 = 4, TY_BOOL = 5
    integer, parameter, public :: OP_VAR = 1, OP_REAL = 2, OP_INT = 3, OP_BOOL = 4, &
        OP_ADD = 5, OP_SUB = 6, OP_MUL = 7, OP_DIV = 8, OP_NEG = 9, OP_LT = 10, &
        OP_LE = 11, OP_GT = 12, OP_GE = 13, OP_EQ = 14, OP_NE = 15, OP_AND = 16, &
        OP_OR = 17, OP_NOT = 18, OP_SELECT = 19, OP_ABS = 20, OP_SQRT = 21, &
        OP_MIN = 22, OP_MAX = 23, OP_FLOOR = 24, OP_CAST = 25, OP_LOAD = 26, &
        OP_IAND = 27, OP_IOR = 28, OP_IEOR = 29, OP_SHIFTL = 30, OP_SHIFTR = 31, &
        OP_BITS = 32, OP_FROM_BITS = 33, OP_AINT = 34
    integer, parameter, public :: V_LOCAL = 1, V_ARGUMENT = 2, V_TABLE = 3, V_COUNTER = 4
    integer, parameter, public :: S_SET = 1, S_IF = 2, S_LOOP = 3, S_EXIT = 4, S_SPLINE = 5, &
        S_CALL = 6

    !> a, b, c are operands, var the variable or the table of a load.
    type :: expr_t
        integer :: op = 0, ty = TY_NONE, a = 0, b = 0, c = 0, var = 0
        integer(int64) :: ival = 0
        real(real64) :: rval = 0.0_real64
    end type expr_t

    !> A scalar. That of an argument is element `element` of `member`, or the argument
    !> itself if `member` is empty.
    type :: var_t
        character(:), allocatable :: name, member
        integer :: ty = TY_NONE, class = V_LOCAL, arg = 0, element = 0
        integer :: subscript(3) = 0
        integer :: rank = 0, sets = 0, reads = 0
        logical :: uniform = .false.
    end type var_t

    !> S_SET var = e. S_IF e then block b1 else b2. S_LOOP var = e, e2 over b1, or without
    !> a counter. S_SPLINE and S_CALL number `var` in the list of splines or calls.
    type :: stmt_t
        integer :: what = 0, var = 0, e = 0, e2 = 0, b1 = 0, b2 = 0
    end type stmt_t

    type :: block_t
        integer :: parent = 0, n = 0
        integer, allocatable :: stmts(:)
        logical :: loop = .false.
    end type block_t

    !> The sums of the coefficients of nq quantities, q fastest and x_3 slowest, over the
    !> n**3 nodes from `corner` with the weights w(i, order, x). sums(q, m) has the orders
    !> 000 100 010 001 200 110 101 020 011 002 of the derivatives, the first four without
    !> second derivatives.
    type :: spline_t
        integer :: table = 0, corner = 0, stride2 = 0, stride3 = 0
        integer :: n = 0, nq = 0, orders = 0, results = 0
        integer, allocatable :: w(:, :, :), sums(:, :)
    end type spline_t

    !> A call of another instance. An argument is the argument whole(k) of this one, or
    !> the variable scalar(k), which the callee sets if written(k).
    type :: call_t
        character(:), allocatable :: name
        integer, allocatable :: whole(:), scalar(:)
        logical, allocatable :: written(:)
    end type call_t

    type :: argument_t
        character(:), allocatable :: name, type
        integer :: ty = TY_NONE
        logical :: uniform = .false., written = .false.
    end type argument_t

    type :: flat_t
        character(:), allocatable :: name
        logical :: out_of_line = .false.
        type(argument_t), allocatable :: args(:)
        type(expr_t), allocatable :: expr(:)
        type(var_t), allocatable :: var(:)
        type(stmt_t), allocatable :: stmt(:)
        type(block_t), allocatable :: block(:)
        type(spline_t), allocatable :: spline(:)
        type(call_t), allocatable :: call(:)
        integer :: n_expr = 0, n_var = 0, n_stmt = 0, n_block = 0
    end type flat_t

    abstract interface
        subroutine visit_i(var)
            integer, intent(in) :: var
        end subroutine visit_i
    end interface

contains

    integer function new_expr(f, op, ty, a, b, c, var) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: op, ty
        integer, intent(in), optional :: a, b, c, var
        type(expr_t), allocatable :: grown(:)

        if (.not. allocated(f%expr)) allocate (f%expr(4096))
        if (f%n_expr == size(f%expr)) then
            allocate (grown(2*f%n_expr))
            grown(:f%n_expr) = f%expr
            call move_alloc(grown, f%expr)
        end if
        f%n_expr = f%n_expr + 1
        id = f%n_expr
        f%expr(id) = expr_t(op=op, ty=ty)
        if (present(a)) f%expr(id)%a = a
        if (present(b)) f%expr(id)%b = b
        if (present(c)) f%expr(id)%c = c
        if (present(var)) f%expr(id)%var = var
    end function new_expr

    integer function new_var(f, name, ty, class) result(id)
        type(flat_t), intent(inout) :: f
        character(*), intent(in) :: name
        integer, intent(in) :: ty, class
        type(var_t), allocatable :: grown(:)
        character(:), allocatable :: unique
        integer :: k, copy

        if (.not. allocated(f%var)) allocate (f%var(1024))
        if (f%n_var == size(f%var)) then
            allocate (grown(2*f%n_var))
            grown(:f%n_var) = f%var
            call move_alloc(grown, f%var)
        end if
        unique = name
        copy = f%n_var
        do while (any_named())
            copy = copy + 1
            unique = name//'_x'//chars(str(copy))
        end do
        f%n_var = f%n_var + 1
        id = f%n_var
        f%var(id)%name = unique
        f%var(id)%member = ''
        f%var(id)%ty = ty
        f%var(id)%class = class

    contains

        logical function any_named()
            do k = 1, f%n_var
                any_named = f%var(k)%name == unique
                if (any_named) return
            end do
            any_named = .false.
        end function any_named

    end function new_var

    integer function new_block(f, parent, loop) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: parent
        logical, intent(in) :: loop
        type(block_t), allocatable :: grown(:)

        if (.not. allocated(f%block)) allocate (f%block(64))
        if (f%n_block == size(f%block)) then
            allocate (grown(2*f%n_block))
            grown(:f%n_block) = f%block
            call move_alloc(grown, f%block)
        end if
        f%n_block = f%n_block + 1
        id = f%n_block
        f%block(id)%parent = parent
        f%block(id)%loop = loop
        allocate (f%block(id)%stmts(16))
    end function new_block

    !> Append a statement to block `into`.
    integer function new_stmt(f, into, what, var, e, e2, b1, b2) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: into, what
        integer, intent(in), optional :: var, e, e2, b1, b2
        type(stmt_t), allocatable :: grown(:)
        integer, allocatable :: more(:)

        if (.not. allocated(f%stmt)) allocate (f%stmt(1024))
        if (f%n_stmt == size(f%stmt)) then
            allocate (grown(2*f%n_stmt))
            grown(:f%n_stmt) = f%stmt
            call move_alloc(grown, f%stmt)
        end if
        f%n_stmt = f%n_stmt + 1
        id = f%n_stmt
        f%stmt(id) = stmt_t(what=what)
        if (present(var)) f%stmt(id)%var = var
        if (present(e)) f%stmt(id)%e = e
        if (present(e2)) f%stmt(id)%e2 = e2
        if (present(b1)) f%stmt(id)%b1 = b1
        if (present(b2)) f%stmt(id)%b2 = b2
        associate (b => f%block(into))
            if (b%n == size(b%stmts)) then
                allocate (more(2*b%n))
                more(:b%n) = b%stmts
                call move_alloc(more, b%stmts)
            end if
            b%n = b%n + 1
            b%stmts(b%n) = id
        end associate
    end function new_stmt

    ! ------------------------------------------------- expressions and their folding --

    pure logical function is_real(ty)
        integer, intent(in) :: ty

        is_real = ty == TY_SP .or. ty == TY_DP
    end function is_real

    logical function is_constant(f, e)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: e

        is_constant = f%expr(e)%op == OP_REAL .or. f%expr(e)%op == OP_INT .or. &
            f%expr(e)%op == OP_BOOL
    end function is_constant

    integer function real_literal(f, value, ty) result(id)
        type(flat_t), intent(inout) :: f
        real(real64), intent(in) :: value
        integer, intent(in) :: ty

        id = new_expr(f, OP_REAL, ty)
        f%expr(id)%rval = value
        if (ty == TY_SP) f%expr(id)%rval = real(real(value, real32), real64)
    end function real_literal

    integer function int_literal(f, value, ty) result(id)
        type(flat_t), intent(inout) :: f
        integer(int64), intent(in) :: value
        integer, intent(in) :: ty

        id = new_expr(f, OP_INT, ty)
        f%expr(id)%ival = value
    end function int_literal

    integer function bool_literal(f, value) result(id)
        type(flat_t), intent(inout) :: f
        logical, intent(in) :: value

        id = new_expr(f, OP_BOOL, TY_BOOL)
        if (value) f%expr(id)%ival = 1
    end function bool_literal

    integer function var_expr(f, var) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: var

        id = new_expr(f, OP_VAR, f%var(var)%ty, var=var)
    end function var_expr

    integer function load_expr(f, table, index) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: table, index

        id = new_expr(f, OP_LOAD, f%var(table)%ty, a=index, var=table)
    end function load_expr

    integer function cast_expr(f, a, ty) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: a, ty
        type(expr_t) :: e

        e = f%expr(a)
        if (e%ty == ty) then
            id = a
        else if (e%op == OP_INT .and. is_real(ty)) then
            id = real_literal(f, real(e%ival, real64), ty)
        else if (e%op == OP_INT) then
            id = int_literal(f, e%ival, ty)
        else if (e%op == OP_REAL .and. is_real(ty)) then
            id = real_literal(f, e%rval, ty)
        else
            id = new_expr(f, OP_CAST, ty, a)
        end if
    end function cast_expr

    pure integer function type_of_result(op, ty) result(res)
        integer, intent(in) :: op, ty

        res = ty
        if (op >= OP_LT .and. op <= OP_NOT) res = TY_BOOL
        if (op == OP_BITS) res = merge(TY_I4, TY_I8, ty == TY_SP)
        if (op == OP_FROM_BITS) res = merge(TY_SP, TY_DP, ty == TY_I4)
    end function type_of_result

    integer function unary(f, op, a) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: op, a
        type(expr_t) :: e

        e = f%expr(a)
        if (e%op == OP_REAL) then
            select case (op)
            case (OP_NEG)
                id = real_literal(f, -e%rval, e%ty)
                return
            case (OP_ABS)
                id = real_literal(f, abs(e%rval), e%ty)
                return
            case (OP_SQRT)
                id = real_literal(f, sqrt(e%rval), e%ty)
                return
            end select
        else if (e%op == OP_INT .and. op == OP_NEG) then
            id = int_literal(f, -e%ival, e%ty)
            return
        else if (e%op == OP_BOOL .and. op == OP_NOT) then
            id = bool_literal(f, e%ival == 0)
            return
        end if
        id = new_expr(f, op, type_of_result(op, e%ty), a)
    end function unary

    integer function select_expr(f, cond, a, b) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: cond, a, b

        if (f%expr(cond)%op == OP_BOOL) then
            id = merge(a, b, f%expr(cond)%ival /= 0)
        else
            id = new_expr(f, OP_SELECT, f%expr(a)%ty, cond, a, b)
        end if
    end function select_expr

    !> Operands of equal type.
    integer function binary(f, op, a, b) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: op, a, b
        type(expr_t) :: x, y

        x = f%expr(a)
        y = f%expr(b)
        id = 0
        if (x%op == OP_REAL .and. y%op == OP_REAL) then
            id = fold_real(f, op, x, y)
        else if (x%op == OP_INT .and. y%op == OP_INT) then
            id = fold_int(f, op, x, y)
        else if (op == OP_AND .or. op == OP_OR) then
            if (x%op == OP_BOOL) then
                id = a
                if ((op == OP_AND) .eqv. (x%ival /= 0)) id = b
            else if (y%op == OP_BOOL) then
                id = b
                if ((op == OP_AND) .eqv. (y%ival /= 0)) id = a
            end if
        else if (y%op == OP_INT .and. (op == OP_ADD .or. op == OP_SUB)) then
            id = shifted_index(f, a, merge(y%ival, -y%ival, op == OP_ADD))
        else if (x%op == OP_INT .and. op == OP_ADD) then
            id = shifted_index(f, b, x%ival)
        else if (y%op == OP_INT .and. op == OP_MUL) then
            if (y%ival == 1) id = a
        else if (x%op == OP_INT .and. op == OP_MUL) then
            if (x%ival == 1) id = b
        end if
        if (id == 0) id = new_expr(f, op, type_of_result(op, x%ty), a, b)
    end function binary

    !> e + by, with the constants of nested sums joined.
    integer function shifted_index(f, e, by) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: e
        integer(int64), intent(in) :: by
        integer(int64) :: total
        integer :: base, ty

        base = e
        total = by
        ty = f%expr(e)%ty
        if (f%expr(e)%op == OP_ADD) then
            if (f%expr(f%expr(e)%b)%op == OP_INT) then
                base = f%expr(e)%a
                total = total + f%expr(f%expr(e)%b)%ival
            end if
        end if
        id = base
        if (total /= 0) id = new_expr(f, OP_ADD, ty, base, int_literal(f, total, ty))
    end function shifted_index

    integer function fold_real(f, op, x, y) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: op
        type(expr_t), intent(in) :: x, y

        id = 0
        select case (op)
        case (OP_ADD)
            id = real_literal(f, x%rval + y%rval, x%ty)
        case (OP_SUB)
            id = real_literal(f, x%rval - y%rval, x%ty)
        case (OP_MUL)
            id = real_literal(f, x%rval*y%rval, x%ty)
        case (OP_DIV)
            if (abs(y%rval) > 0.0_real64) id = real_literal(f, x%rval/y%rval, x%ty)
        case (OP_LT)
            id = bool_literal(f, x%rval < y%rval)
        case (OP_GT)
            id = bool_literal(f, x%rval > y%rval)
        end select
    end function fold_real

    integer function fold_int(f, op, x, y) result(id)
        type(flat_t), intent(inout) :: f
        integer, intent(in) :: op
        type(expr_t), intent(in) :: x, y

        id = 0
        select case (op)
        case (OP_ADD)
            id = int_literal(f, x%ival + y%ival, x%ty)
        case (OP_SUB)
            id = int_literal(f, x%ival - y%ival, x%ty)
        case (OP_MUL)
            ! Products that leave the range wrap at run time only.
            if (abs(x%ival) < 2_int64**31 .and. abs(y%ival) < 2_int64**31) &
                id = int_literal(f, x%ival*y%ival, x%ty)
        case (OP_DIV)
            if (y%ival /= 0) id = int_literal(f, x%ival/y%ival, x%ty)
        case (OP_LT)
            id = bool_literal(f, x%ival < y%ival)
        case (OP_LE)
            id = bool_literal(f, x%ival <= y%ival)
        case (OP_GT)
            id = bool_literal(f, x%ival > y%ival)
        case (OP_GE)
            id = bool_literal(f, x%ival >= y%ival)
        case (OP_EQ)
            id = bool_literal(f, x%ival == y%ival)
        case (OP_NE)
            id = bool_literal(f, x%ival /= y%ival)
        case (OP_MIN)
            id = int_literal(f, min(x%ival, y%ival), x%ty)
        case (OP_MAX)
            id = int_literal(f, max(x%ival, y%ival), x%ty)
        end select
    end function fold_int

    ! -------------------------------------------------------------------- analysis --

    pure function operands(e) result(kids)
        type(expr_t), intent(in) :: e
        integer :: kids(3)

        kids = [e%a, e%b, e%c]
    end function operands

    !> Call visit for every variable that the expression e reads, tables included.
    recursive subroutine for_each_var(f, e, visit)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: e
        procedure(visit_i) :: visit

        if (e == 0) return
        if (f%expr(e)%op == OP_VAR .or. f%expr(e)%op == OP_LOAD) call visit(f%expr(e)%var)
        call for_each_var(f, f%expr(e)%a, visit)
        call for_each_var(f, f%expr(e)%b, visit)
        call for_each_var(f, f%expr(e)%c, visit)
    end subroutine for_each_var

    !> Number of operations below a block.
    recursive integer function block_weight(f, b) result(w)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: b
        integer :: k

        w = 0
        if (b == 0) return
        do k = 1, f%block(b)%n
            associate (s => f%stmt(f%block(b)%stmts(k)))
                w = w + expr_weight(f, s%e) + expr_weight(f, s%e2) + &
                    block_weight(f, s%b1) + block_weight(f, s%b2)
                if (s%what == S_SPLINE .or. s%what == S_LOOP .or. s%what == S_CALL) &
                    w = w + 1000
            end associate
        end do
    end function block_weight

    recursive integer function expr_weight(f, e) result(w)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: e

        w = 0
        if (e == 0) return
        if (f%expr(e)%op > OP_BOOL) w = 1
        w = w + expr_weight(f, f%expr(e)%a) + expr_weight(f, f%expr(e)%b) + &
            expr_weight(f, f%expr(e)%c)
    end function expr_weight

    !> Variables that have the same value in every lane. Those set in a branch or a loop
    !> that the lanes leave at different times, or twice, are not among them.
    subroutine mark_uniform(f)
        type(flat_t), intent(inout) :: f
        logical :: changed, uniform
        integer :: k

        call count_uses(f)
        do k = 1, f%n_var
            f%var(k)%uniform = .true.
            if (f%var(k)%class == V_ARGUMENT) f%var(k)%uniform = f%args(f%var(k)%arg)%uniform
            if (f%var(k)%class == V_LOCAL .and. f%var(k)%sets /= 1) f%var(k)%uniform = .false.
        end do
        do k = 1, size(f%spline)
            f%var(pack(f%spline(k)%sums, f%spline(k)%sums > 0))%uniform = .false.
        end do
        do k = 1, size(f%call)
            associate (c => f%call(k))
                f%var(pack(c%scalar, c%scalar > 0 .and. c%written))%uniform = .false.
            end associate
        end do
        do
            changed = .false.
            call visit_block(1, .true.)
            if (.not. changed) exit
        end do

    contains

        recursive subroutine visit_block(b, same)
            integer, intent(in) :: b
            logical, intent(in) :: same
            integer :: i

            if (b == 0) return
            do i = 1, f%block(b)%n
                associate (s => f%stmt(f%block(b)%stmts(i)))
                    select case (s%what)
                    case (S_SET)
                        uniform = same
                        call for_each_var(f, s%e, check)
                        if (.not. uniform .and. f%var(s%var)%uniform) then
                            f%var(s%var)%uniform = .false.
                            changed = .true.
                        end if
                    case (S_IF)
                        uniform = same
                        call for_each_var(f, s%e, check)
                        block
                            logical :: inner
                            inner = uniform
                            call visit_block(s%b1, inner)
                            call visit_block(s%b2, inner)
                        end block
                    case (S_LOOP)
                        call visit_block(s%b1, .false.)
                    end select
                end associate
            end do
        end subroutine visit_block

        subroutine check(var)
            integer, intent(in) :: var

            if (.not. f%var(var)%uniform) uniform = .false.
        end subroutine check

    end subroutine mark_uniform

    subroutine count_uses(f)
        type(flat_t), intent(inout) :: f
        integer :: k

        f%var(:f%n_var)%sets = 0
        f%var(:f%n_var)%reads = 0
        call visit_block(1)

    contains

        recursive subroutine visit_block(b)
            integer, intent(in) :: b
            integer :: i, j, x

            if (b == 0) return
            do i = 1, f%block(b)%n
                associate (s => f%stmt(f%block(b)%stmts(i)))
                    call for_each_var(f, s%e, read_it)
                    call for_each_var(f, s%e2, read_it)
                    if (s%what == S_SET) f%var(s%var)%sets = f%var(s%var)%sets + 1
                    if (s%what == S_SPLINE) then
                        associate (p => f%spline(s%var))
                            call read_it(p%corner)
                            call read_it(p%stride2)
                            call read_it(p%stride3)
                            do x = 1, 3
                                do j = 1, p%orders
                                    do k = 1, p%n
                                        call read_it(p%w(k, j, x))
                                    end do
                                end do
                            end do
                            do k = 1, size(p%sums, 2)
                                do j = 1, p%nq
                                    f%var(p%sums(j, k))%sets = f%var(p%sums(j, k))%sets + 1
                                end do
                            end do
                        end associate
                    end if
                    if (s%what == S_CALL) then
                        associate (c => f%call(s%var))
                            do k = 1, size(c%scalar)
                                if (c%scalar(k) == 0) cycle
                                call read_it(c%scalar(k))
                                if (c%written(k)) f%var(c%scalar(k))%sets = &
                                    f%var(c%scalar(k))%sets + 1
                            end do
                        end associate
                    end if
                    call visit_block(s%b1)
                    call visit_block(s%b2)
                end associate
            end do
        end subroutine visit_block

        subroutine read_it(var)
            integer, intent(in) :: var

            f%var(var)%reads = f%var(var)%reads + 1
        end subroutine read_it

    end subroutine count_uses

    !> Drop assignments to variables that nothing reads, and empty branches.
    subroutine remove_unused(f)
        type(flat_t), intent(inout) :: f
        logical :: changed

        do
            call count_uses(f)
            changed = .false.
            call clean(1)
            if (.not. changed) exit
        end do

    contains

        recursive subroutine clean(b)
            integer, intent(in) :: b
            integer :: i, kept, id
            logical :: keep

            if (b == 0) return
            kept = 0
            do i = 1, f%block(b)%n
                id = f%block(b)%stmts(i)
                keep = .true.
                select case (f%stmt(id)%what)
                case (S_SET)
                    associate (v => f%var(f%stmt(id)%var))
                        keep = v%class /= V_LOCAL .or. v%reads > 0
                    end associate
                case (S_IF)
                    call clean(f%stmt(id)%b1)
                    call clean(f%stmt(id)%b2)
                    keep = f%block(f%stmt(id)%b1)%n > 0
                    if (f%stmt(id)%b2 > 0) keep = keep .or. f%block(f%stmt(id)%b2)%n > 0
                case (S_LOOP)
                    call clean(f%stmt(id)%b1)
                end select
                if (.not. keep) then
                    changed = .true.
                    cycle
                end if
                kept = kept + 1
                f%block(b)%stmts(kept) = id
            end do
            f%block(b)%n = kept
        end subroutine clean

    end subroutine remove_unused

end module fortgen_program_ir

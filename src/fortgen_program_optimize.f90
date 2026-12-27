module fortgen_program_optimize
    !! From the statements of a flattened kernel program to the same program with every
    !! value computed once, where it is needed.
    !!
    !! 1. Values. The statements are run with expressions in place of numbers. Every value
    !!    is a node of one graph that is simplified as it grows and holds equal values
    !!    once. Only branches, loops, exits, calls and spline sums keep a place, in a tree
    !!    of regions. Where paths meet, a variable of the program gets a new name for each
    !!    value that may arrive, and each path writes its value there.
    !! 2. Life. Values that no call, exit or argument needs are dropped.
    !! 3. Placement. A value is computed in the outermost region that needs it, ahead of
    !!    the first use, but outside of loops that do not change it. A table is read only
    !!    where the program reads it, since the position may be invalid elsewhere. A value
    !!    with one use becomes a part of that expression if this stays readable.
    !! 4. Variables. All names of one variable of the program share its storage. A value
    !!    that is read after the storage has a new one is copied first.
    !! 5. Masks. A write needs a mask in a block of lanes only if a lane that does not take
    !!    part reads the old value later.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortgen_program_ir
    implicit none
    private

    public :: optimize_program

    !> A write to the variable `var` for the name `phi`, 0 if it is needed anyway, and the
    !> place from which on `var` is known as `phi`.
    integer, parameter :: S_WRITE = 101, S_NAME = 102

    !> Operations up to which a value with one use stays in the expression that uses it.
    integer, parameter :: SHORT = 12
    !> New operations up to which both sides of a branch are computed and one is selected:
    !> for lanes, which mostly compute both sides anyway, and on a device.
    integer, parameter :: CHEAP_LANES = 60, CHEAP_DEVICE = 4

    type :: item_t
        integer :: what = 0, e = 0, e2 = 0, b1 = 0, b2 = 0, var = 0, phi = 0
    end type item_t

    !> `other` is the other side of a branch.
    type :: region_t
        integer :: parent = 0, n = 0, other = 0
        !> `whole`: some lane needs all that the region computes.
        logical :: loop = .false., whole = .false.
        type(item_t), allocatable :: item(:)
    end type region_t

    !> A name of variable `var`, or of none for a counter or a result of a call. `region`
    !> is where it gets its value. If it is needed, so is `also`.
    type :: name_t
        integer :: var = 0, region = 0, also = 0
        logical :: needed = .false., clash = .false.
    end type name_t

    !> The regions in which a value is computed, and the variable for it in each.
    type :: place_t
        integer, allocatable :: region(:), var(:)
    end type place_t

    !> The variables that a loop sets and their names after it.
    type :: leaving_t
        integer, allocatable :: var(:), phi(:)
    end type leaving_t

    type :: work_t
        !> The program, the graph and the result. Variables of the program keep their
        !> numbers. Names and new variables follow.
        type(flat_t) :: f, g, h
        logical :: lanes = .false.
        integer :: n_old = 0
        type(region_t), allocatable :: region(:)
        integer :: n_region = 0
        type(name_t), allocatable :: name(:)
        !> The value of each variable of the program, and the region that first computed a
        !> node.
        integer, allocatable :: now(:), born(:)
        !> The procedure of the program that a node comes from.
        integer, allocatable :: from(:)
        integer :: n_born = 0
        integer, allocatable :: memo(:), stamp(:)
        integer :: time = 0
        type(leaving_t), allocatable :: leaving(:)
        !> Of each node: variable of the program that got it first, innermost loop with a
        !> name below it, whether a table is read below it, uses, and size of its text.
        integer, allocatable :: hint(:), loop_of(:), uses(:), user(:), length(:)
        logical, allocatable :: loads(:), needed(:), alone(:), same(:)
        type(place_t), allocatable :: place(:)
        !> Indices that are made valid in the lanes that do not take part: node, region of
        !> the first read, smallest offset, and the variables for them.
        integer, allocatable :: safe_node(:), safe_born(:), safe_region(:), safe_var(:)
        integer, allocatable :: base_node(:), base_born(:)
        integer(int64), allocatable :: base_low(:)
    end type work_t

contains

    !> The program f for a block of lanes, or for one thread of a device.
    subroutine optimize_program(f, lanes, h)
        type(flat_t), intent(in) :: f
        logical, intent(in) :: lanes
        type(flat_t), intent(out) :: h
        type(work_t) :: w
        logical :: reached
        integer, allocatable :: given(:)
        integer :: k, id, root

        w%f = f
        w%lanes = lanes
        w%n_old = f%n_var
        allocate (w%region(64), w%name(f%n_var + 1024), w%now(f%n_var), w%born(0), &
            w%loads(0), w%from(0))
        allocate (w%memo(f%n_expr), w%stamp(f%n_expr), w%leaving(0))
        allocate (w%safe_node(0), w%safe_born(0), w%safe_region(0), w%safe_var(0))
        allocate (w%base_node(0), w%base_born(0), w%base_low(0))
        w%stamp = 0
        w%now = 0
        w%g%name = f%name
        w%g%out_of_line = f%out_of_line
        w%g%args = f%args
        w%g%array = f%array
        w%g%source = f%source
        w%g%leaf = f%leaf
        w%g%var = f%var
        w%g%n_var = f%n_var
        allocate (w%g%expr(4096), w%g%spline(0), w%g%call(0))
        call start_hash(w%g)

        root = new_region(w, 0, .false.)
        w%region(root)%whole = .true.
        do k = 1, f%n_var
            if (f%var(k)%arg > 0) w%g%var(k)%uniform = f%args(f%var(k)%arg)%uniform
            if (f%var(k)%class /= V_ARGUMENT .or. f%var(k)%arg == 0) cycle
            id = new_name(w, k, root)
            call add_item(w, root, item_t(what=S_NAME, var=k, phi=id))
            w%now(k) = var_expr(w%g, id)
        end do
        call mark_born(w, root)
        given = w%now
        call read_block(w, 1, root, reached)
        do k = 1, f%n_var
            if (f%var(k)%class == V_ARGUMENT .and. w%now(k) /= given(k)) &
                call add_item(w, root, item_t(what=S_WRITE, var=k, e=w%now(k)))
        end do
        call find_needed(w)
        call place_values(w)
        call write_result(w)
        call share_storage(w)
        call join_copies(w)
        call free_writes(w)
        call name_variables(w)
        call move_result(w, h)
    end subroutine optimize_program

    ! --------------------------------------------------------------------- regions --

    integer function new_region(w, parent, loop) result(id)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: parent
        logical, intent(in) :: loop
        type(region_t), allocatable :: grown(:)

        if (w%n_region == size(w%region)) then
            allocate (grown(2*w%n_region))
            grown(:w%n_region) = w%region
            call move_alloc(grown, w%region)
        end if
        w%n_region = w%n_region + 1
        id = w%n_region
        w%region(id)%parent = parent
        w%region(id)%loop = loop
        allocate (w%region(id)%item(8))
    end function new_region

    subroutine add_item(w, r, item)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: r
        type(item_t), intent(in) :: item
        type(item_t), allocatable :: grown(:)

        associate (q => w%region(r))
            if (q%n == size(q%item)) then
                allocate (grown(2*q%n))
                grown(:q%n) = q%item
                call move_alloc(grown, q%item)
            end if
            q%n = q%n + 1
            q%item(q%n) = item
        end associate
    end subroutine add_item

    !> Whether region a is b or around it.
    pure logical function holds(w, a, b)
        type(work_t), intent(in) :: w
        integer, intent(in) :: a, b
        integer :: r

        r = b
        do while (r > 0 .and. r /= a)
            r = w%region(r)%parent
        end do
        holds = r == a
    end function holds

    pure integer function loop_around(w, r) result(loop)
        type(work_t), intent(in) :: w
        integer, intent(in) :: r

        loop = r
        do while (loop > 0)
            if (w%region(loop)%loop) return
            loop = w%region(loop)%parent
        end do
    end function loop_around

    ! ---------------------------------------------------------------------- values --

    integer function add_var(w, ty, class) result(id)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: ty, class
        type(var_t), allocatable :: grown(:)
        type(name_t), allocatable :: more(:)

        if (w%g%n_var == size(w%g%var)) then
            allocate (grown(2*w%g%n_var))
            grown(:w%g%n_var) = w%g%var
            call move_alloc(grown, w%g%var)
        end if
        w%g%n_var = w%g%n_var + 1
        id = w%g%n_var
        if (id > size(w%name)) then
            allocate (more(2*id))
            more(:size(w%name)) = w%name
            call move_alloc(more, w%name)
        end if
        w%g%var(id)%name = ''
        w%g%var(id)%member = ''
        w%g%var(id)%ty = ty
        w%g%var(id)%class = class
    end function add_var

    !> A new name for the variable `var`, which has its value from region r on.
    integer function new_name(w, var, r) result(id)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: var, r

        id = add_var(w, (w%g%var(var)%ty), V_LOCAL)
        w%name(id)%var = var
        w%name(id)%region = r
    end function new_name

    !> The name that a node is, or 0.
    pure integer function name_in(w, node) result(id)
        type(work_t), intent(in) :: w
        integer, intent(in) :: node

        id = 0
        if (node == 0) return
        if (w%g%expr(node)%op == OP_VAR) id = w%g%expr(node)%var
    end function name_in

    !> The node for expression e of the program at this point, in region r.
    integer function value(w, e, r) result(id)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: e, r

        w%time = w%time + 1
        id = node_for(w, e)
        call mark_born(w, r)
    end function value

    !> The nodes that are new belong to region r.
    subroutine mark_born(w, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: r
        integer, allocatable :: grown(:)
        logical, allocatable :: more(:)
        integer :: k, kid(3)

        if (w%g%n_expr > size(w%born)) then
            allocate (grown(2*w%g%n_expr), more(2*w%g%n_expr))
            grown(:w%n_born) = w%born(:w%n_born)
            more(:w%n_born) = w%loads(:w%n_born)
            call move_alloc(grown, w%born)
            allocate (grown(2*w%g%n_expr))
            grown(:w%n_born) = w%from(:w%n_born)
            call move_alloc(grown, w%from)
            call move_alloc(more, w%loads)
        end if
        do k = w%n_born + 1, w%g%n_expr
            w%born(k) = r
            w%from(k) = w%g%origin
            associate (x => w%g%expr(k))
                w%loads(k) = x%op == OP_LOAD .or. (x%op == OP_DIV .and. &
                    .not. is_real(x%ty))
                kid = operands(x)
            end associate
            w%loads(k) = w%loads(k) .or. any(w%loads(pack(kid, kid > 0)))
        end do
        w%n_born = w%g%n_expr
    end subroutine mark_born

    recursive integer function node_for(w, e) result(id)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: e
        type(expr_t) :: x
        integer :: a, b, c

        if (w%stamp(e) == w%time) then
            id = w%memo(e)
            return
        end if
        x = w%f%expr(e)
        a = 0
        b = 0
        c = 0
        if (x%a > 0) a = node_for(w, x%a)
        if (x%b > 0) b = node_for(w, x%b)
        if (x%c > 0) c = node_for(w, x%c)
        select case (x%op)
        case (OP_VAR)
            id = w%now(x%var)
            ! Nothing is known of a variable that was never set.
            if (id == 0) id = zero(w, x%ty)
        case (OP_REAL, OP_INT, OP_BOOL)
            id = copy_expr(w%g, x)
        case (OP_SELECT)
            id = select_expr(w%g, a, b, c)
        case (OP_CAST)
            id = cast_expr(w%g, a, x%ty)
        case (OP_LOAD)
            id = load_expr(w%g, x%var, a)
        case default
            if (b > 0) then
                id = binary(w%g, x%op, a, b)
            else
                id = unary(w%g, x%op, a)
            end if
        end select
        w%stamp(e) = w%time
        w%memo(e) = id
    end function node_for

    integer function zero(w, ty) result(id)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: ty

        if (is_real(ty)) then
            id = copy_expr(w%g, expr_t(op=OP_REAL, ty=ty))
        else if (ty == TY_BOOL) then
            id = bool_literal(w%g, .false.)
        else
            id = int_literal(w%g, 0_int64, ty)
        end if
    end function zero

    ! ------------------------------------------------------------------ statements --

    !> Statements of block b of the program in region r. reached tells whether the end is.
    recursive subroutine read_block(w, b, r, reached)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: b, r
        logical, intent(out) :: reached
        type(stmt_t) :: s
        integer :: i, k, e

        reached = .true.
        if (b == 0) return
        do i = 1, w%f%block(b)%n
            s = w%f%stmt(w%f%block(b)%stmts(i))
            w%g%origin = s%origin
            select case (s%what)
            case (S_SET)
                e = value(w, s%e, r)
                w%now(s%var) = e
                call suggest(w, e, s%var)
            case (S_IF)
                call read_branch(w, s, r, reached)
            case (S_LOOP)
                call read_loop(w, s, r)
            case (S_SPLINE)
                call read_spline(w, s%var, r)
            case (S_CALL)
                call read_call(w, s%var, r)
            case (S_EXIT)
                associate (l => w%leaving(size(w%leaving)))
                    do k = 1, size(l%var)
                        if (w%now(l%var(k)) == 0) cycle
                        call add_item(w, r, item_t(what=S_WRITE, var=l%var(k), &
                            e=w%now(l%var(k)), phi=l%phi(k)))
                    end do
                end associate
                call add_item(w, r, item_t(what=S_EXIT))
                reached = .false.
            end select
            if (.not. reached) return
        end do
    end subroutine read_block

    !> The variable of the program whose name a value gets.
    subroutine suggest(w, node, var)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, var
        integer, allocatable :: grown(:)

        ! These words name temporaries for which fortgen_mnemonic found nothing to say.
        if (index(w%f%var(var)%name, 'prod') + index(w%f%var(var)%name, 'total') + &
            index(w%f%var(var)%name, 'held') > 0) return
        if (.not. allocated(w%hint)) allocate (w%hint(4096), source=0)
        if (node > size(w%hint)) then
            allocate (grown(2*node), source=0)
            grown(:size(w%hint)) = w%hint
            call move_alloc(grown, w%hint)
        end if
        ! The shortest name that the program has for it.
        if (w%hint(node) > 0) then
            if (len(w%f%var(w%hint(node))%name) <= len(w%f%var(var)%name)) return
        end if
        w%hint(node) = var
    end subroutine suggest

    pure recursive logical function leaves(f, b) result(yes)
        !! Whether block b always ends with an EXIT.
        type(flat_t), intent(in) :: f
        integer, intent(in) :: b
        integer :: i

        yes = .false.
        if (b == 0) return
        do i = 1, f%block(b)%n
            associate (s => f%stmt(f%block(b)%stmts(i)))
                if (s%what == S_EXIT) yes = .true.
                if (s%what == S_IF) yes = yes .or. (leaves(f, s%b1) .and. &
                    leaves(f, s%b2))
            end associate
        end do
    end function leaves

    pure recursive logical function has_exit(f, b) result(yes)
        !! Whether block b can end the loop around it.
        type(flat_t), intent(in) :: f
        integer, intent(in) :: b
        integer :: i

        yes = .false.
        if (b == 0) return
        do i = 1, f%block(b)%n
            associate (s => f%stmt(f%block(b)%stmts(i)))
                if (s%what == S_EXIT) yes = .true.
                if (s%what == S_IF) yes = yes .or. has_exit(f, s%b1) .or. &
                    has_exit(f, s%b2)
            end associate
        end do
    end function has_exit

    recursive subroutine read_branch(w, s, r, reached)
        type(work_t), intent(inout) :: w
        type(stmt_t), intent(in) :: s
        integer, intent(in) :: r
        logical, intent(out) :: reached
        integer, allocatable :: before(:), first(:), second(:)
        integer :: cond, r1, r2, k, old, phi, x, y
        logical :: reached_1, reached_2, is_empty

        cond = value(w, s%e, r)
        reached = .true.
        if (w%g%expr(cond)%op == OP_BOOL) then
            call read_block(w, merge(s%b1, s%b2, w%g%expr(cond)%ival /= 0), r, reached)
            return
        end if
        call hand_over(w, s, r)
        before = w%now
        if (leaves(w%f, s%b1) .or. leaves(w%f, s%b2)) then
            ! The other side goes on in this region.
            r1 = new_region(w, r, .false.)
            if (leaves(w%f, s%b1)) then
                call read_block(w, s%b1, r1, reached_1)
                w%now = before
                call add_item(w, r, item_t(what=S_IF, e=cond, b1=r1))
                call read_block(w, s%b2, r, reached)
            else
                call read_block(w, s%b2, r1, reached_1)
                w%now = before
                cond = unary(w%g, OP_NOT, cond)
                call mark_born(w, r)
                call add_item(w, r, item_t(what=S_IF, e=cond, b1=r1))
                call read_block(w, s%b1, r, reached)
            end if
            return
        end if
        old = w%g%n_expr
        r1 = new_region(w, r, .false.)
        call read_block(w, s%b1, r1, reached_1)
        first = w%now
        w%now = before
        r2 = new_region(w, r, .false.)
        w%region(r1)%other = r2
        w%region(r2)%other = r1
        call read_block(w, s%b2, r2, reached_2)
        second = w%now
        w%now = before
        if (is_cheap(w, r, r1, r2, old, first, second)) then
            do k = 1, w%n_old
                if (first(k) == second(k)) then
                    w%now(k) = first(k)
                else if (first(k) == 0 .or. second(k) == 0) then
                    w%now(k) = max(first(k), second(k))
                else
                    w%now(k) = select_expr(w%g, cond, first(k), second(k))
                end if
            end do
            w%born(old + 1:w%n_born) = r
            call mark_born(w, r)
            return
        end if
        phi = w%g%n_var
        is_empty = w%region(r2)%n == 0
        do k = 1, w%n_old
            if (first(k) == second(k)) then
                w%now(k) = first(k)
                cycle
            end if
            x = new_name(w, k, r)
            w%now(k) = var_expr(w%g, x)
            if (first(k) > 0) call add_item(w, r1, item_t(what=S_WRITE, var=k, &
                e=first(k), phi=x))
            if (second(k) == 0) cycle
            ! A value from ahead of the branch can be written there.
            y = r2
            if (is_empty .and. second(k) <= old .and. is_valid_in(w, second(k), r)) y = r
            call add_item(w, y, item_t(what=S_WRITE, var=k, e=second(k), phi=x))
        end do
        call mark_born(w, r)
        call add_item(w, r, item_t(what=S_IF, e=cond, b1=r1, b2=r2))
        do x = phi + 1, w%g%n_var
            if (w%name(x)%region == r .and. w%name(x)%var > 0) then
                if (name_in(w, w%now(w%name(x)%var)) == x) &
                    call add_item(w, r, item_t(what=S_NAME, var=w%name(x)%var, phi=x))
            end if
        end do
    end subroutine read_branch

    !> Whether both sides only compute a few values that are valid without the condition.
    logical function is_cheap(w, r, r1, r2, old, first, second)
        type(work_t), intent(in) :: w
        integer, intent(in) :: r, r1, r2, old, first(:), second(:)
        integer :: k, count

        is_cheap = .false.
        if (w%region(r1)%n > 0 .or. w%region(r2)%n > 0) return
        count = 0
        do k = old + 1, w%g%n_expr
            if (w%loads(k)) return
            if (w%g%expr(k)%op > OP_BOOL) count = count + 1
        end do
        do k = 1, w%n_old
            if (first(k) == second(k)) cycle
            if (.not. is_valid_in(w, first(k), r)) return
            if (.not. is_valid_in(w, second(k), r)) return
        end do
        is_cheap = count <= merge(CHEAP_LANES, CHEAP_DEVICE, w%lanes)
    end function is_cheap

    !> Whether region r may compute a node, which reads a table only where the program did.
    pure logical function is_valid_in(w, node, r) result(yes)
        type(work_t), intent(in) :: w
        integer, intent(in) :: node, r

        yes = .true.
        if (node == 0) return
        if (w%loads(node)) yes = holds(w, w%born(node), r)
    end function is_valid_in

    !> A side of the branch that calls something with a whole argument needs the values of
    !> the argument in place. Written ahead of the branch, they serve both sides.
    subroutine hand_over(w, s, r)
        type(work_t), intent(inout) :: w
        type(stmt_t), intent(in) :: s
        integer, intent(in) :: r
        logical :: handed(size(w%f%args))
        integer :: k, id

        handed = .false.
        call find_handed(w%f, s%b1, handed)
        call find_handed(w%f, s%b2, handed)
        do k = 1, w%n_old
            if (w%f%var(k)%class /= V_ARGUMENT .or. w%now(k) == 0) cycle
            if (.not. handed(w%f%var(k)%arg)) cycle
            id = name_in(w, w%now(k))
            if (id > 0) then
                if (w%name(id)%var == k) cycle
            end if
            call write_through(w, k, w%now(k), r)
        end do
        call mark_born(w, r)
    end subroutine hand_over

    !> Write a value to its variable and use it from there.
    subroutine write_through(w, var, node, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: var, node, r
        integer :: id

        id = new_name(w, var, r)
        call add_item(w, r, item_t(what=S_WRITE, var=var, e=node, phi=id))
        call add_item(w, r, item_t(what=S_NAME, var=var, phi=id))
        w%now(var) = var_expr(w%g, id)
    end subroutine write_through

    !> The arguments that the calls in block b get as a whole.
    recursive subroutine find_handed(f, b, handed)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: b
        logical, intent(inout) :: handed(:)
        integer :: i, k

        if (b == 0) return
        do i = 1, f%block(b)%n
            associate (s => f%stmt(f%block(b)%stmts(i)))
                call find_handed(f, s%b1, handed)
                call find_handed(f, s%b2, handed)
                if (s%what /= S_CALL) cycle
                associate (c => f%call(s%var))
                    do k = 1, size(c%whole)
                        if (c%whole(k) > 0) handed(c%whole(k)) = .true.
                    end do
                end associate
            end associate
        end do
    end subroutine find_handed

    recursive subroutine read_loop(w, s, r)
        type(work_t), intent(inout) :: w
        type(stmt_t), intent(in) :: s
        integer, intent(in) :: r
        type(leaving_t) :: l
        logical :: set(w%n_old), reached
        integer, allocatable :: head(:)
        integer :: k, e, e2, body, counter

        e = 0
        e2 = 0
        counter = 0
        set = .false.
        call find_set(w%f, s%b1, set)
        l%var = pack([(k, k=1, w%n_old)], set)
        body = new_region(w, r, .true.)
        ! The loop ends when no lane is left, and an exit can be the one of the last lane.
        w%region(body)%whole = .not. has_exit(w%f, s%b1)
        if (s%var > 0) then
            e = value(w, s%e, r)
            e2 = value(w, s%e2, r)
            counter = add_var(w, TY_I4, V_COUNTER)
            w%g%var(counter)%name = w%f%var(s%var)%name
            w%name(counter)%region = body
            w%g%var(counter)%uniform = .true.
            w%now(s%var) = var_expr(w%g, counter)
        end if
        allocate (l%phi(size(l%var)), head(size(l%var)))
        do k = 1, size(l%var)
            head(k) = new_name(w, l%var(k), body)
            if (w%now(l%var(k)) > 0) call add_item(w, r, item_t(what=S_WRITE, &
                var=l%var(k), e=w%now(l%var(k)), phi=head(k)))
            w%now(l%var(k)) = var_expr(w%g, head(k))
            call add_item(w, body, item_t(what=S_NAME, var=l%var(k), phi=head(k)))
            l%phi(k) = new_name(w, l%var(k), r)
            ! A loop that ends by its counter leaves the variable as the next turn finds it.
            if (s%var > 0) w%name(l%phi(k))%also = head(k)
        end do
        call mark_born(w, body)
        w%leaving = [w%leaving, l]
        call read_block(w, s%b1, body, reached)
        w%leaving = w%leaving(:size(w%leaving) - 1)
        do k = 1, size(l%var)
            call write_early(w, body, l%var(k), l%phi(k), reached)
        end do
        do k = 1, size(l%var)
            if (reached) call add_item(w, body, item_t(what=S_WRITE, var=l%var(k), &
                e=w%now(l%var(k)), phi=head(k)))
        end do
        call add_item(w, r, item_t(what=S_LOOP, e=e, e2=e2, b1=body, var=counter))
        do k = 1, size(l%var)
            call add_item(w, r, item_t(what=S_NAME, var=l%var(k), phi=l%phi(k)))
            w%now(l%var(k)) = var_expr(w%g, l%phi(k))
        end do
        call mark_born(w, r)
    end subroutine read_loop

    !> If a loop leaves `var` with one value at its end and at the last of its exits, write
    !> the value once, ahead of these.
    subroutine write_early(w, body, var, phi, reached)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: body, var, phi
        logical, intent(in) :: reached
        type(item_t), allocatable :: tail(:)
        integer :: i, node, first, count, id
        logical :: found, equal

        node = 0
        count = 0
        if (reached) then
            node = w%now(var)
            count = 1
        end if
        first = 0
        do i = w%region(body)%n, 1, -1
            if (w%region(body)%item(i)%what /= S_IF) cycle
            found = .false.
            equal = .true.
            call visit(w%region(body)%item(i)%b1, 0)
            call visit(w%region(body)%item(i)%b2, 0)
            if (.not. found) cycle
            if (.not. equal) exit
            first = i
            count = count + 1
        end do
        if (count < 2 .or. first == 0 .or. node == 0) return
        if (.not. is_valid_in(w, node, body)) return
        id = name_in(w, node)
        if (id > 0) then
            ! The variable has this value already.
            if (w%name(id)%var == var) return
        end if
        tail = w%region(body)%item(first:w%region(body)%n)
        w%region(body)%n = first - 1
        id = new_name(w, var, body)
        call add_item(w, body, item_t(what=S_WRITE, var=var, e=node, phi=id))
        call add_item(w, body, item_t(what=S_NAME, var=var, phi=id))
        node = var_expr(w%g, id)
        call mark_born(w, body)
        do i = 1, size(tail)
            call visit(tail(i)%b1, (node))
            call visit(tail(i)%b2, (node))
            call add_item(w, body, tail(i))
        end do
        w%now(var) = node

    contains

        !> Compare the values for phi in region r with node, or replace them.
        recursive subroutine visit(r, by)
            integer, intent(in) :: r, by
            integer :: j

            if (r == 0) return
            do j = 1, w%region(r)%n
                associate (q => w%region(r)%item(j))
                    call visit(q%b1, by)
                    call visit(q%b2, by)
                    if (q%what /= S_WRITE .or. q%phi /= phi) cycle
                    found = .true.
                    if (by > 0) then
                        q%e = by
                    else
                        if (node == 0) node = q%e
                        if (node /= q%e) equal = .false.
                    end if
                end associate
            end do
        end subroutine visit

    end subroutine write_early

    !> The variables that block b sets.
    recursive subroutine find_set(f, b, set)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: b
        logical, intent(inout) :: set(:)
        integer :: i, k, j

        if (b == 0) return
        do i = 1, f%block(b)%n
            associate (s => f%stmt(f%block(b)%stmts(i)))
                select case (s%what)
                case (S_SET)
                    set(s%var) = .true.
                case (S_IF, S_LOOP)
                    call find_set(f, s%b1, set)
                    call find_set(f, s%b2, set)
                case (S_SPLINE)
                    set(reshape(f%spline(s%var)%sums, [size(f%spline(s%var)%sums)])) = &
                        .true.
                case (S_CALL)
                    associate (c => f%call(s%var))
                        do k = 1, size(c%whole)
                            if (.not. c%written(k)) cycle
                            if (c%whole(k) == 0) then
                                set(c%scalar(k)) = .true.
                                cycle
                            end if
                            do j = 1, size(set)
                                if (f%var(j)%class == V_ARGUMENT .and. &
                                    f%var(j)%arg == c%whole(k)) set(j) = .true.
                            end do
                        end do
                    end associate
                end select
            end associate
        end do
    end subroutine find_set

    !> In the copy of the spline, variables of the program are replaced by nodes, and the
    !> sums by new variables.
    subroutine read_spline(w, id, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: id, r
        type(spline_t) :: p
        integer :: i, j, k, sum

        p = w%f%spline(id)
        p%corner = w%now(p%corner)
        p%stride2 = w%now(p%stride2)
        p%stride3 = w%now(p%stride3)
        do k = 1, 3
            do j = 1, p%orders
                do i = 1, p%n
                    p%w(i, j, k) = w%now(p%w(i, j, k))
                    if (p%w(i, j, k) == 0) error stop 'optimize_program: weight not set'
                end do
            end do
        end do
        do k = 1, p%results
            do j = 1, p%nq
                sum = add_var(w, (w%g%var(p%sums(j, k))%ty), V_LOCAL)
                w%name(sum)%region = r
                w%g%var(sum)%name = w%f%var(p%sums(j, k))%name
                w%now(p%sums(j, k)) = var_expr(w%g, sum)
                p%sums(j, k) = sum
            end do
        end do
        call mark_born(w, r)
        w%g%spline = [w%g%spline, p]
        call add_item(w, r, item_t(what=S_SPLINE, var=size(w%g%spline)))
    end subroutine read_spline

    !> In the copy of the call, a variable that it only reads is replaced by its node. The
    !> others go through the storage of the variable.
    subroutine read_call(w, id, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: id, r
        type(call_t) :: c
        integer :: k, j

        c = w%f%call(id)
        allocate (c%reads(0))
        do k = 1, size(c%whole)
            if (c%whole(k) > 0) then
                do j = 1, w%n_old
                    if (belongs(j)) call through(j, .true.)
                end do
            else if (c%written(k)) then
                if (c%leaf) cycle
                call through(c%scalar(k), c%read(k))
                c%scalar(k) = name_in(w, w%now(c%scalar(k)))
            else
                c%scalar(k) = w%now(c%scalar(k))
                if (c%scalar(k) == 0) error stop 'optimize_program: argument not set'
            end if
        end do
        call mark_born(w, r)
        if (c%leaf) then
            c%phi = 0*c%scalar
            do k = 1, size(c%scalar)
                if (c%written(k)) c%phi(k) = new_name(w, c%scalar(k), r)
            end do
        end if
        w%g%call = [w%g%call, c]
        call add_item(w, r, item_t(what=S_CALL, var=size(w%g%call)))
        if (c%leaf) then
            do k = 1, size(c%scalar)
                if (.not. c%written(k)) cycle
                call add_item(w, r, item_t(what=S_NAME, var=c%scalar(k), phi=c%phi(k)))
                w%now(c%scalar(k)) = var_expr(w%g, c%phi(k))
            end do
            call mark_born(w, r)
            return
        end if
        do k = 1, size(c%whole)
            if (.not. c%written(k)) cycle
            if (c%whole(k) == 0) then
                ! What the callee leaves alone keeps the value that was there.
                call after((w%name(c%scalar(k))%var), merge(c%scalar(k), 0, c%kept(k)))
                cycle
            end if
            do j = 1, w%n_old
                if (belongs(j)) call after(j, 0)
            end do
        end do
        call mark_born(w, r)

    contains

        pure logical function belongs(var)
            integer, intent(in) :: var

            belongs = w%f%var(var)%class == V_ARGUMENT .and. w%f%var(var)%arg == c%whole(k)
        end function belongs

        !> Have the value in the storage of the variable and use it from there. The write
        !> is needed if the callee reads it or if somebody does afterwards.
        subroutine through(var, read)
            integer, intent(in) :: var
            logical, intent(in) :: read
            integer :: phi

            phi = name_in(w, w%now(var))
            if (phi > 0) then
                if (w%name(phi)%var /= var) phi = 0
            end if
            if (phi == 0) then
                phi = new_name(w, var, r)
                if (w%now(var) > 0) call add_item(w, r, item_t(what=S_WRITE, var=var, &
                    e=w%now(var), phi=phi))
                call add_item(w, r, item_t(what=S_NAME, var=var, phi=phi))
                w%now(var) = var_expr(w%g, phi)
            end if
            if (read) c%reads = [c%reads, w%now(var)]
        end subroutine through

        subroutine after(var, before)
            integer, intent(in) :: var, before
            integer :: phi

            phi = new_name(w, var, r)
            w%name(phi)%also = before
            call add_item(w, r, item_t(what=S_NAME, var=var, phi=phi))
            w%now(var) = var_expr(w%g, phi)
        end subroutine after

    end subroutine read_call

    ! ------------------------------------------------------------------------ life --

    subroutine find_needed(w)
        type(work_t), intent(inout) :: w
        logical :: changed
        integer :: k

        allocate (w%needed(w%g%n_expr), source=.false.)
        do
            changed = .false.
            call visit(1)
            do k = w%n_old + 1, w%g%n_var
                if (.not. w%name(k)%needed .or. w%name(k)%also <= 0) cycle
                if (w%name(w%name(k)%also)%needed) cycle
                w%name(w%name(k)%also)%needed = .true.
                changed = .true.
            end do
            if (.not. changed) exit
        end do

    contains

        recursive subroutine visit(r)
            integer, intent(in) :: r
            integer :: i

            if (r == 0) return
            do i = w%region(r)%n, 1, -1
                associate (q => w%region(r)%item(i))
                    if (.not. is_needed(w, q)) cycle
                    call need(q%e)
                    call need(q%e2)
                    if (q%what == S_SPLINE) then
                        associate (p => w%g%spline(q%var))
                            call need(p%corner)
                            call need(p%stride2)
                            call need(p%stride3)
                            call need_all(reshape(p%w, [size(p%w)]))
                        end associate
                    else if (q%what == S_CALL) then
                        associate (c => w%g%call(q%var))
                            call need_all(pack(c%scalar, c%whole == 0 .and. .not. &
                                c%written))
                            call need_all(c%reads)
                        end associate
                    end if
                    call visit(q%b1)
                    call visit(q%b2)
                end associate
            end do
        end subroutine visit

        subroutine need_all(node)
            integer, intent(in) :: node(:)
            integer :: j

            do j = 1, size(node)
                call need(node(j))
            end do
        end subroutine need_all

        recursive subroutine need(node)
            integer, intent(in) :: node

            if (node == 0) return
            if (w%needed(node)) return
            w%needed(node) = .true.
            changed = .true.
            associate (x => w%g%expr(node))
                if (x%op == OP_VAR) w%name(x%var)%needed = .true.
                call need(x%a)
                call need(x%b)
                call need(x%c)
            end associate
        end subroutine need

    end subroutine find_needed

    recursive logical function is_needed(w, q) result(yes)
        type(work_t), intent(in) :: w
        type(item_t), intent(in) :: q
        integer :: k

        yes = .true.
        select case (q%what)
        case (S_WRITE, S_NAME)
            if (q%phi > 0) yes = w%name(q%phi)%needed
        case (S_IF)
            yes = has_effect(w, q%b1, .true.) .or. has_effect(w, q%b2, .true.)
        case (S_LOOP)
            yes = has_effect(w, q%b1, .false.)
        case (S_SPLINE)
            yes = .false.
            associate (p => w%g%spline(q%var))
                do k = 1, p%results
                    yes = yes .or. any(w%name(p%sums(:, k))%needed)
                end do
            end associate
        case (S_CALL)
            associate (c => w%g%call(q%var))
                if (c%leaf) yes = any(w%name(pack(c%phi, c%written))%needed)
            end associate
        end select
    end function is_needed

    recursive logical function has_effect(w, r, exits) result(yes)
        type(work_t), intent(in) :: w
        integer, intent(in) :: r
        logical, intent(in) :: exits
        integer :: i

        yes = .false.
        if (r == 0) return
        do i = 1, w%region(r)%n
            associate (q => w%region(r)%item(i))
                select case (q%what)
                case (S_EXIT)
                    yes = exits
                case (S_NAME)
                case (S_IF)
                    yes = has_effect(w, q%b1, exits) .or. has_effect(w, q%b2, exits)
                case default
                    yes = is_needed(w, q)
                end select
            end associate
            if (yes) return
        end do
    end function has_effect

    ! ------------------------------------------------------------------- placement --

    subroutine place_values(w)
        type(work_t), intent(inout) :: w
        integer :: n, k, r, node

        n = w%g%n_expr
        allocate (w%loop_of(n), w%uses(n), w%user(n), w%length(n), source=0)
        allocate (w%alone(n), w%same(n), source=.false.)
        allocate (w%place(n))
        do k = 1, n
            allocate (w%place(k)%region(0))
        end do
        if (.not. allocated(w%hint)) allocate (w%hint(n), source=0)
        if (size(w%hint) < n) w%hint = [w%hint, spread(0, 1, n - size(w%hint))]
        do node = 1, n
            call inherit(w, node)
        end do
        do r = 1, w%n_region
            if (is_live(w, r)) call use_items(w, r)
        end do
        do node = n, 1, -1
            if (.not. w%needed(node) .or. is_leaf(w, node)) cycle
            call settle(w, node)
            associate (x => w%g%expr(node))
                call use_node(w, x%a, node)
                call use_node(w, x%b, node)
                call use_node(w, x%c, node)
            end associate
        end do
        do node = 1, n
            if (.not. w%needed(node) .or. is_leaf(w, node)) cycle
            call choose_alone(w, node)
        end do
        if (w%lanes) call find_bases(w)
    end subroutine place_values

    pure logical function is_leaf(w, node)
        type(work_t), intent(in) :: w
        integer, intent(in) :: node

        is_leaf = w%g%expr(node)%op == OP_VAR .or. is_constant(w%g, node)
    end function is_leaf

    !> Whether region r is part of the result.
    recursive logical function is_live(w, r) result(yes)
        type(work_t), intent(in) :: w
        integer, intent(in) :: r
        integer :: i

        yes = r == 1
        if (yes) return
        associate (outer => w%region(w%region(r)%parent))
            do i = 1, outer%n
                if (outer%item(i)%what /= S_IF .and. outer%item(i)%what /= S_LOOP) cycle
                if (outer%item(i)%b1 /= r .and. outer%item(i)%b2 /= r) cycle
                yes = is_needed(w, outer%item(i)) .and. is_live(w, w%region(r)%parent)
                return
            end do
        end associate
    end function is_live

    !> What a node takes over from its operands.
    subroutine inherit(w, node)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node
        integer :: kid(3), k

        associate (x => w%g%expr(node))
            if (x%op == OP_VAR) then
                w%loop_of(node) = loop_around(w, w%name(x%var)%region)
                w%same(node) = w%g%var(x%var)%uniform
                if (w%name(x%var)%var > 0) then
                    associate (v => w%g%var(w%name(x%var)%var))
                        if (v%class == V_ARGUMENT) w%same(node) = &
                            w%g%args(v%arg)%uniform
                    end associate
                end if
                return
            end if
            w%same(node) = .true.
            if (x%op == OP_LOAD) w%same(node) = is_constant(w%g, x%a) .or. &
                w%region(w%born(node))%whole
            kid = operands(x)
            do k = 1, 3
                if (kid(k) == 0) cycle
                w%same(node) = w%same(node) .and. w%same(kid(k))
                if (w%loop_of(kid(k)) == 0) cycle
                if (w%loop_of(node) == 0) then
                    w%loop_of(node) = w%loop_of(kid(k))
                else if (holds(w, w%loop_of(node), w%loop_of(kid(k)))) then
                    w%loop_of(node) = w%loop_of(kid(k))
                end if
            end do
        end associate
    end subroutine inherit

    subroutine use_items(w, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: r
        integer :: i, k

        do i = 1, w%region(r)%n
            associate (q => w%region(r)%item(i))
                if (.not. is_needed(w, q)) cycle
                k = 1
                ! The mask of each side has the condition.
                if (q%what == S_IF .and. w%lanes .and. q%b2 > 0) then
                    if (has_effect(w, q%b2, .true.)) k = 2
                end if
                call use_in(w, q%e, r, k)
                call use_in(w, q%e2, r, 1)
                if (q%what == S_SPLINE) then
                    associate (p => w%g%spline(q%var))
                        ! Two uses make a variable.
                        call use_in(w, p%corner, r, 2)
                        call use_in(w, p%stride2, r, 2)
                        call use_in(w, p%stride3, r, 2)
                        block
                            integer :: node(size(p%w))
                            node = reshape(p%w, [size(p%w)])
                            do k = 1, size(node)
                                call use_in(w, node(k), r, 2)
                            end do
                        end block
                    end associate
                else if (q%what == S_CALL) then
                    associate (c => w%g%call(q%var))
                        do k = 1, size(c%whole)
                            if (c%whole(k) == 0 .and. .not. c%written(k)) &
                                call use_in(w, c%scalar(k), r, 2)
                        end do
                    end associate
                end if
            end associate
        end do
    end subroutine use_items

    subroutine use_in(w, node, r, count)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, r, count

        if (node == 0) return
        w%uses(node) = w%uses(node) + count
        if (all(w%place(node)%region /= r)) w%place(node)%region = [w%place(node)%region, r]
    end subroutine use_in

    subroutine use_node(w, node, by)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, by
        integer :: k

        if (node == 0) return
        if (is_leaf(w, node)) return
        w%uses(node) = w%uses(node) + 1
        w%user(node) = by
        do k = 1, size(w%place(by)%region)
            associate (r => w%place(by)%region(k))
                if (all(w%place(node)%region /= r)) &
                    w%place(node)%region = [w%place(node)%region, r]
            end associate
        end do
    end subroutine use_node

    !> From the regions that use a node to those that compute it.
    subroutine settle(w, node)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node
        integer, allocatable :: r(:)
        logical, allocatable :: keep(:)
        integer :: k, j, loop, outer

        r = w%place(node)%region
        do k = 1, size(r)
            do
                loop = loop_around(w, r(k))
                if (loop == 0) exit
                if (w%loop_of(node) > 0) then
                    if (holds(w, loop, w%loop_of(node))) exit
                end if
                outer = w%region(loop)%parent
                if (w%loads(node) .and. .not. holds(w, w%born(node), outer)) exit
                r(k) = outer
            end do
        end do
        ! What both sides of a branch compute is computed ahead of it.
        do k = 1, size(r)
            do while (w%region(r(k))%other > 0)
                if (all(r /= w%region(r(k))%other)) exit
                outer = w%region(r(k))%parent
                if (.not. is_valid_in(w, node, outer)) exit
                where (r == w%region(r(k))%other) r = outer
                r(k) = outer
            end do
        end do
        allocate (keep(size(r)), source=.true.)
        do k = 1, size(r)
            do j = 1, size(r)
                if (j == k .or. .not. keep(j)) cycle
                if (r(j) == r(k)) then
                    if (j < k) keep(k) = .false.
                else if (holds(w, r(j), r(k))) then
                    if (.not. w%loads(node) .or. holds(w, w%born(node), r(j))) &
                        keep(k) = .false.
                end if
            end do
        end do
        w%place(node)%region = pack(r, keep)
        allocate (w%place(node)%var(count(keep)), source=0)
    end subroutine settle

    !> Whether a node has a variable, or stands in the one expression that uses it.
    subroutine choose_alone(w, node)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node
        integer :: kid(3), k
        logical :: inside

        kid = operands(w%g%expr(node))
        w%length(node) = 1
        do k = 1, 3
            if (kid(k) == 0) cycle
            if (is_leaf(w, kid(k)) .or. w%alone(kid(k))) cycle
            w%length(node) = w%length(node) + w%length(kid(k))
        end do
        inside = w%uses(node) == 1 .and. w%length(node) <= SHORT
        if (inside .and. w%user(node) > 0) then
            associate (mine => w%place(node)%region, x => w%g%expr(w%user(node)))
                associate (its => w%place(w%user(node))%region)
                    inside = size(mine) == size(its)
                    do k = 1, size(mine)
                        inside = inside .and. any(its == mine(k))
                    end do
                end associate
                if (w%lanes) then
                    ! The text of a floor has its operand several times, and what is the
                    ! same in all lanes stays out of the loop over them.
                    if (x%op == OP_FLOOR) inside = .false.
                    if (w%same(node) .and. .not. w%same(w%user(node))) inside = .false.
                end if
            end associate
        end if
        w%alone(node) = .not. inside
    end subroutine choose_alone

    !> For each index less its constant, the smallest constant of the reads that the
    !> program makes together.
    subroutine find_bases(w)
        type(work_t), intent(inout) :: w
        integer :: node, base, k
        integer(int64) :: offset

        do node = 1, w%g%n_expr
            if (.not. w%needed(node) .or. w%g%expr(node)%op /= OP_LOAD) cycle
            if (is_constant(w%g, w%g%expr(node)%a)) cycle
            call split_index(w, w%g%expr(node)%a, base, offset)
            do k = 1, size(w%base_node)
                if (w%base_node(k) == base .and. w%base_born(k) == w%born(node)) exit
            end do
            if (k > size(w%base_node)) then
                w%base_node = [w%base_node, base]
                w%base_born = [w%base_born, w%born(node)]
                w%base_low = [w%base_low, offset]
            else
                w%base_low(k) = min(w%base_low(k), offset)
            end if
        end do
    end subroutine find_bases

    pure subroutine split_index(w, node, base, offset)
        type(work_t), intent(in) :: w
        integer, intent(in) :: node
        integer, intent(out) :: base
        integer(int64), intent(out) :: offset

        base = node
        offset = 0
        if (w%g%expr(node)%op /= OP_ADD) return
        if (w%g%expr(w%g%expr(node)%b)%op /= OP_INT) return
        base = w%g%expr(node)%a
        offset = w%g%expr(w%g%expr(node)%b)%ival
    end subroutine split_index

    ! ------------------------------------------------------------- the new program --

    subroutine write_result(w)
        type(work_t), intent(inout) :: w
        integer :: r, k

        w%h%name = w%g%name
        w%h%out_of_line = w%g%out_of_line
        w%h%args = w%g%args
        allocate (w%h%spline(0), w%h%call(0))
        do r = 1, w%n_region
            k = new_block(w%h, w%region(r)%parent, w%region(r)%loop)
        end do
        call write_region(w, 1)
    end subroutine write_result

    recursive subroutine write_region(w, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: r
        type(item_t) :: q
        integer :: i, e, e2, unused

        do i = 1, w%region(r)%n
            q = w%region(r)%item(i)
            if (.not. is_needed(w, q)) cycle
            select case (q%what)
            case (S_WRITE)
                e = use(w, q%e, r)
                w%h%origin = w%from(q%e)
                unused = new_stmt(w%h, r, S_SET, var=q%var, e=e)
            case (S_NAME)
                unused = new_stmt(w%h, r, S_NAME, var=q%phi)
            case (S_IF)
                e = use(w, q%e, r)
                call write_region(w, q%b1)
                if (q%b2 > 0) then
                    call write_region(w, q%b2)
                    if (w%h%block(q%b2)%n == 0) q%b2 = 0
                end if
                unused = new_stmt(w%h, r, S_IF, e=e, b1=q%b1, b2=q%b2)
            case (S_LOOP)
                e = 0
                e2 = 0
                if (q%var > 0) then
                    e = use(w, q%e, r)
                    e2 = use(w, q%e2, r)
                end if
                call write_region(w, q%b1)
                unused = new_stmt(w%h, r, S_LOOP, var=q%var, e=e, e2=e2, b1=q%b1)
            case (S_EXIT)
                unused = new_stmt(w%h, r, S_EXIT)
            case (S_SPLINE)
                call write_spline(w, q%var, r)
            case (S_CALL)
                call write_call(w, q%var, r)
            end select
        end do
    end subroutine write_region

    subroutine write_spline(w, id, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: id, r
        type(spline_t) :: p
        integer :: i, j, k, unused

        p = w%g%spline(id)
        p%corner = variable(w, p%corner, r, .false.)
        p%stride2 = variable(w, p%stride2, r, .false.)
        p%stride3 = variable(w, p%stride3, r, .false.)
        do k = 1, 3
            do j = 1, p%orders
                do i = 1, p%n
                    p%w(i, j, k) = variable(w, p%w(i, j, k), r, .false.)
                end do
            end do
        end do
        w%h%spline = [w%h%spline, p]
        unused = new_stmt(w%h, r, S_SPLINE, var=size(w%h%spline))
    end subroutine write_spline

    subroutine write_call(w, id, r)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: id, r
        type(call_t) :: c
        integer :: k, unused

        c = w%g%call(id)
        do k = 1, size(c%whole)
            if (c%whole(k) == 0 .and. .not. c%written(k)) &
                c%scalar(k) = variable(w, c%scalar(k), r, w%lanes)
        end do
        w%h%call = [w%h%call, c]
        unused = new_stmt(w%h, r, S_CALL, var=size(w%h%call))
    end subroutine write_call

    !> The variable that holds a node, with a value for each lane if `varying`.
    integer function variable(w, node, r, varying) result(var)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, r
        logical, intent(in) :: varying
        integer :: e, unused

        e = use(w, node, r)
        if (w%h%expr(e)%op == OP_VAR .and. .not. (varying .and. w%same(node))) then
            var = w%h%expr(e)%var
            return
        end if
        var = add_var(w, w%g%expr(node)%ty, V_LOCAL)
        w%g%var(var)%constant = .true.
        w%g%var(var)%uniform = w%same(node) .and. .not. varying
        unused = new_stmt(w%h, r, S_SET, var=var, e=e)
    end function variable

    !> The expression for a node in region r. A variable for it gets its value in the region
    !> where the node is placed, ahead of the statement there that is being written.
    recursive integer function use(w, node, r) result(e)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, r
        integer :: k, best, var, unused

        if (is_leaf(w, node)) then
            e = copy_expr(w%h, w%g%expr(node))
            return
        end if
        if (.not. w%alone(node)) then
            e = tree(w, node, r)
            return
        end if
        best = 0
        associate (p => w%place(node))
            do k = 1, size(p%region)
                if (.not. holds(w, p%region(k), r)) cycle
                if (best > 0) then
                    ! One that has its value already, else the innermost.
                    if (p%var(best) > 0) cycle
                    if (p%var(k) == 0 .and. holds(w, p%region(k), p%region(best))) cycle
                end if
                best = k
            end do
        end associate
        if (best == 0) error stop 'optimize_program: value without a place'
        if (w%place(node)%var(best) == 0) then
            e = tree(w, node, w%place(node)%region(best))
            var = add_var(w, w%g%expr(node)%ty, V_LOCAL)
            w%g%var(var)%constant = .true.
            w%g%var(var)%uniform = w%same(node)
            if (w%hint(node) > 0) w%g%var(var)%name = w%f%var(w%hint(node))%name
            w%h%origin = w%from(node)
            unused = new_stmt(w%h, w%place(node)%region(best), S_SET, var=var, e=e)
            w%place(node)%var(best) = var
        end if
        e = read_var(w, w%place(node)%var(best))
    end function use

    !> The variable `var` in an expression of the result.
    integer function read_var(w, var) result(e)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: var

        e = copy_expr(w%h, expr_t(op=OP_VAR, ty=w%g%var(var)%ty, var=var))
    end function read_var

    recursive integer function tree(w, node, r) result(e)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, r
        type(expr_t) :: x

        x = w%g%expr(node)
        if (x%op == OP_LOAD .and. w%lanes .and. .not. w%same(node) .and. r > 1) then
            x%a = safe_index(w, node, r)
        else
            if (x%a > 0) x%a = use(w, x%a, r)
        end if
        if (x%b > 0) x%b = use(w, x%b, r)
        if (x%c > 0) x%c = use(w, x%c, r)
        e = copy_expr(w%h, x)
    end function tree

    !> The index of a read, valid also in the lanes that skip it. These take the first
    !> positions of the table, and as many of them as the program reads together.
    integer function safe_index(w, node, r) result(e)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: node, r
        integer :: base, k, var, unused
        integer(int64) :: offset
        type(expr_t) :: x

        if (is_constant(w%g, w%g%expr(node)%a)) then
            e = use(w, w%g%expr(node)%a, r)
            return
        end if
        call split_index(w, w%g%expr(node)%a, base, offset)
        var = 0
        do k = 1, size(w%safe_node)
            if (w%safe_node(k) == base .and. w%safe_born(k) == w%born(node) .and. &
                w%safe_region(k) == r) var = w%safe_var(k)
        end do
        if (var == 0) then
            do k = 1, size(w%base_node)
                if (w%base_node(k) == base .and. w%base_born(k) == w%born(node)) exit
            end do
            x = expr_t(op=OP_SAFE, ty=w%g%expr(base)%ty, ival=1 - w%base_low(k))
            x%a = use(w, base, r)
            var = add_var(w, x%ty, V_LOCAL)
            w%g%var(var)%constant = .true.
            w%g%var(var)%name = 'at'
            unused = new_stmt(w%h, r, S_SET, var=var, e=copy_expr(w%h, x))
            w%safe_node = [w%safe_node, base]
            w%safe_born = [w%safe_born, w%born(node)]
            w%safe_region = [w%safe_region, r]
            w%safe_var = [w%safe_var, var]
        end if
        e = shifted_index(w%h, read_var(w, var), offset)
    end function safe_index

    ! ------------------------------------------------------------- shared storage --

    !> Let all names of a variable share it. Where a name is read after the variable has
    !> another value, it gets a copy at its start.
    subroutine share_storage(w)
        type(work_t), intent(inout) :: w
        integer, allocatable :: held(:), copy(:)
        logical :: reached
        integer :: k, i, var

        allocate (held(w%n_old), source=0)
        call check_block(w, 1, held, reached)
        allocate (copy(w%g%n_var), source=0)
        do k = w%n_old + 1, size(copy)
            if (.not. w%name(k)%clash) cycle
            copy(k) = add_var(w, (w%g%var(k)%ty), V_LOCAL)
            w%g%var(copy(k))%constant = .true.
            w%g%var(copy(k))%name = w%g%var(w%name(k)%var)%name
        end do
        do k = 1, w%h%n_expr
            associate (x => w%h%expr(k))
                if (x%op == OP_VAR) x%var = home(x%var)
            end associate
        end do
        do k = 1, size(w%h%spline)
            associate (p => w%h%spline(k))
                p%corner = home(p%corner)
                p%stride2 = home(p%stride2)
                p%stride3 = home(p%stride3)
                do i = 1, size(p%w, 3)
                    p%w(:, :, i) = reshape(homes(reshape(p%w(:, :, i), &
                        [size(p%w(:, :, i))])), shape(p%w(:, :, i)))
                end do
            end associate
        end do
        do k = 1, size(w%h%call)
            associate (c => w%h%call(k))
                do i = 1, size(c%scalar)
                    if (c%whole(i) > 0) cycle
                    if (c%written(i)) then
                        if (.not. c%leaf) c%scalar(i) = w%name(c%scalar(i))%var
                    else
                        c%scalar(i) = home(c%scalar(i))
                    end if
                end do
            end associate
        end do
        ! The place where a name starts makes the copy.
        do k = 1, w%h%n_stmt
            associate (s => w%h%stmt(k))
                if (s%what /= S_NAME) cycle
                var = copy(s%var)
                if (var == 0) then
                    s%what = 0
                    cycle
                end if
                i = w%name(s%var)%var
                s%what = S_SET
                s%var = var
            end associate
            w%h%stmt(k)%e = read_var(w, i)
        end do

    contains

        integer function home(name) result(at)
            integer, intent(in) :: name

            at = name
            if (name <= w%n_old .or. name > size(copy)) return
            if (copy(name) > 0) then
                at = copy(name)
            else if (w%name(name)%var > 0) then
                at = w%name(name)%var
            end if
        end function home

        function homes(name) result(at)
            integer, intent(in) :: name(:)
            integer :: at(size(name)), j

            do j = 1, size(name)
                at(j) = home(name(j))
            end do
        end function homes

    end subroutine share_storage

    !> Follow which name each variable holds, and mark the names that are read when it
    !> holds another. Writes of what is there already are dropped.
    recursive subroutine check_block(w, b, held, reached)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: b
        integer, intent(inout) :: held(:)
        logical, intent(out) :: reached
        integer, allocatable :: first(:), second(:)
        integer :: i, j, k, id, name
        logical :: reached_1, reached_2
        logical, allocatable :: set(:)

        reached = .true.
        if (b == 0) return
        do i = 1, w%h%block(b)%n
            id = w%h%block(b)%stmts(i)
            associate (s => w%h%stmt(id))
                call read_it(variables_read(w%h, s%e))
                call read_it(variables_read(w%h, s%e2))
                select case (s%what)
                case (S_NAME)
                    held(w%name(s%var)%var) = s%var
                case (S_SET)
                    if (s%var > w%n_old) cycle
                    name = 0
                    if (w%h%expr(s%e)%op == OP_VAR) name = w%h%expr(s%e)%var
                    if (is_constant(w%h, s%e)) then
                        ! Minus the number of an expression stands for a constant.
                        name = -s%e
                        if (held(s%var) < 0) then
                            if (equal(w%h%expr(-held(s%var)), w%h%expr(s%e))) &
                                name = held(s%var)
                        end if
                    end if
                    if (name /= 0 .and. held(s%var) == name) then
                        s%what = 0
                        cycle
                    end if
                    held(s%var) = name
                case (S_IF)
                    first = held
                    second = held
                    call check_block(w, s%b1, first, reached_1)
                    call check_block(w, s%b2, second, reached_2)
                    if (reached_1 .and. reached_2) then
                        where (first == second)
                            held = first
                        elsewhere
                            held = 0
                        end where
                    else if (reached_1) then
                        held = first
                    else
                        held = second
                    end if
                case (S_LOOP)
                    if (allocated(set)) deallocate (set)
                    allocate (set(w%n_old), source=.false.)
                    call find_written(w, s%b1, set)
                    where (set) held = 0
                    first = held
                    call check_block(w, s%b1, first, reached_1)
                case (S_EXIT)
                    reached = .false.
                    return
                case (S_SPLINE)
                    associate (p => w%h%spline(s%var))
                        call read_it(p%corner)
                        call read_it(p%stride2)
                        call read_it(p%stride3)
                        do j = 1, 3
                            do k = 1, p%orders
                                call read_all(p%w(:, k, j))
                            end do
                        end do
                    end associate
                case (S_CALL)
                    associate (c => w%h%call(s%var))
                        call read_all(pack(c%scalar, c%whole == 0))
                    end associate
                end select
            end associate
        end do

    contains

        subroutine read_all(var)
            integer, intent(in) :: var(:)
            integer :: m

            do m = 1, size(var)
                call read_it(var(m))
            end do
        end subroutine read_all

        impure elemental subroutine read_it(var)
            integer, intent(in) :: var

            if (var <= w%n_old) return
            if (w%name(var)%var == 0) return
            if (held(w%name(var)%var) /= var) w%name(var)%clash = .true.
        end subroutine read_it

    end subroutine check_block

    !> The variables of the program that block b writes.
    recursive subroutine find_written(w, b, set)
        type(work_t), intent(in) :: w
        integer, intent(in) :: b
        logical, intent(inout) :: set(:)
        integer :: i

        if (b == 0) return
        do i = 1, w%h%block(b)%n
            associate (s => w%h%stmt(w%h%block(b)%stmts(i)))
                select case (s%what)
                case (S_SET)
                    if (s%var <= w%n_old) set(s%var) = .true.
                case (S_NAME)
                    set(w%name(s%var)%var) = .true.
                case (S_IF, S_LOOP)
                    call find_written(w, s%b1, set)
                    call find_written(w, s%b2, set)
                end select
            end associate
        end do
    end subroutine find_written

    !> A value t whose only place is the variable v is computed there: t = e and v = t
    !> become v = e, if nothing needs v in between or t after v changes.
    subroutine join_copies(w)
        type(work_t), intent(inout) :: w
        integer :: b, i, k, v, t

        do b = 1, w%h%n_block
            do i = 1, w%h%block(b)%n
                associate (s => w%h%stmt(w%h%block(b)%stmts(i)))
                    if (s%what /= S_SET .or. s%var > w%n_old) cycle
                    if (w%h%expr(s%e)%op /= OP_VAR) cycle
                    v = s%var
                    t = w%h%expr(s%e)%var
                    if (t <= w%n_old) cycle
                    if (w%g%var(v)%class /= V_LOCAL .or. w%g%var(v)%array > 0) cycle
                    if (.not. w%g%var(t)%constant .or. w%g%var(t)%uniform) cycle
                    if (w%g%var(t)%ty /= w%g%var(v)%ty) cycle
                    if (.not. can_join(w%h, v, t)) cycle
                    s%what = 0
                end associate
                do k = 1, w%h%n_expr
                    associate (x => w%h%expr(k))
                        if (x%op == OP_VAR .and. x%var == t) x%var = v
                    end associate
                end do
                do k = 1, w%h%n_stmt
                    associate (s => w%h%stmt(k))
                        if (s%what == S_SET .and. s%var == t) s%var = v
                    end associate
                end do
                do k = 1, size(w%h%spline)
                    associate (p => w%h%spline(k))
                        if (p%corner == t) p%corner = v
                        if (p%stride2 == t) p%stride2 = v
                        if (p%stride3 == t) p%stride3 = v
                        where (p%w == t) p%w = v
                    end associate
                end do
                do k = 1, size(w%h%call)
                    where (w%h%call(k)%scalar == t) w%h%call(k)%scalar = v
                end do
            end do
        end do
    end subroutine join_copies

    !> Whether one storage can hold both v and the value t.
    logical function can_join(f, v, t) result(ok)
        type(flat_t), intent(in) :: f
        integer, intent(in) :: v, t
        logical :: here(2), leaving(2), marking, reached

        ! The storage has the right content for v, and for t.
        here = [.true., .false.]
        leaving = .true.
        marking = .true.
        ok = .true.
        call follow(1, here, leaving, reached)

    contains

        recursive subroutine follow(b, here, leaving, reached)
            integer, intent(in) :: b
            logical, intent(inout) :: here(2), leaving(2)
            logical, intent(out) :: reached
            logical :: first(2), second(2), left(2), on_1, on_2, outer
            integer :: i, k

            reached = .true.
            if (b == 0) return
            do i = 1, f%block(b)%n
                if (.not. ok) return
                associate (s => f%stmt(f%block(b)%stmts(i)))
                    if (s%what == 0) cycle
                    if (s%what == S_SET .and. s%var == v) then
                        if (f%expr(s%e)%op == OP_VAR .and. f%expr(s%e)%var == t) then
                            if (marking .and. .not. here(2)) ok = .false.
                            here(1) = .true.
                            cycle
                        end if
                    end if
                    if (s%e > 0) call read_expr(s%e, here)
                    if (s%e2 > 0) call read_expr(s%e2, here)
                    select case (s%what)
                    case (S_SET)
                        if (s%var == v) here = [.true., .false.]
                        if (s%var == t) here = [.false., .true.]
                    case (S_IF)
                        first = here
                        second = here
                        call follow(s%b1, first, leaving, on_1)
                        call follow(s%b2, second, leaving, on_2)
                        if (on_1 .and. on_2) then
                            here = first .and. second
                        else if (on_1) then
                            here = first
                        else
                            here = second
                        end if
                    case (S_LOOP)
                        outer = marking
                        marking = .false.
                        do
                            first = here
                            left = .true.
                            call follow(s%b1, first, left, on_1)
                            if (.not. on_1) first = .true.
                            if (all(here .eqv. (here .and. first))) exit
                            here = here .and. first
                        end do
                        marking = outer
                        first = here
                        left = .true.
                        call follow(s%b1, first, left, on_1)
                        here = here .and. left
                    case (S_EXIT)
                        leaving = leaving .and. here
                        reached = .false.
                        return
                    case (S_SPLINE)
                        associate (p => f%spline(s%var))
                            call check_var([p%corner, p%stride2, p%stride3], here)
                            call check_var(reshape(p%w, [size(p%w)]), here)
                            if (any(p%sums == v)) here = [.true., .false.]
                        end associate
                    case (S_CALL)
                        associate (c => f%call(s%var))
                            do k = 1, size(c%scalar)
                                if (.not. (c%leaf .and. c%written(k))) &
                                    call check_var(c%scalar(k:k), here)
                            end do
                            if (any(c%scalar == v .and. c%written)) here = [.true., .false.]
                        end associate
                    end select
                end associate
            end do
        end subroutine follow

        subroutine check_var(var, here)
            integer, intent(in) :: var(:)
            logical, intent(in) :: here(2)

            if (.not. marking) return
            if (any(var == v) .and. .not. here(1)) ok = .false.
            if (any(var == t) .and. .not. here(2)) ok = .false.
        end subroutine check_var

        recursive subroutine read_expr(e, here)
            integer, intent(in) :: e
            logical, intent(in) :: here(2)

            if (e == 0 .or. .not. marking) return
            associate (x => f%expr(e))
                if (x%op == OP_VAR) call check_var([x%var], here)
                call read_expr(x%a, here)
                call read_expr(x%b, here)
                call read_expr(x%c, here)
            end associate
        end subroutine read_expr

    end function can_join

    ! ----------------------------------------------------------------------- masks --

    subroutine free_writes(w)
        type(work_t), intent(inout) :: w
        logical, allocatable :: live(:), others(:), after(:)
        integer :: k

        allocate (live(w%n_old), others(w%n_old), after(w%n_old), source=.false.)
        do k = 1, w%n_old
            live(k) = w%g%var(k)%class == V_ARGUMENT
        end do
        call free_block(w, 1, live, others, after)
    end subroutine free_writes

    !> Backwards through block b. live has the variables that the lanes in b read later,
    !> others those that the lanes outside do, and after those read behind the loop.
    recursive subroutine free_block(w, b, live, others, after)
        type(work_t), intent(inout) :: w
        integer, intent(in) :: b
        logical, intent(inout) :: live(:)
        logical, intent(in) :: others(:), after(:)
        logical, allocatable :: first(:), second(:), head(:), next(:)
        integer :: i, k, j
        type(stmt_t) :: s

        if (b == 0) return
        do i = w%h%block(b)%n, 1, -1
            s = w%h%stmt(w%h%block(b)%stmts(i))
            select case (s%what)
            case (S_SET)
                w%h%stmt(w%h%block(b)%stmts(i))%free = .true.
                if (s%var <= w%n_old) then
                    w%h%stmt(w%h%block(b)%stmts(i))%free = .not. others(s%var)
                    live(s%var) = .false.
                end if
            case (S_IF)
                second = live
                call free_block(w, s%b2, second, others .or. live, after)
                first = live
                call free_block(w, s%b1, first, others .or. second, after)
                live = first .or. second
            case (S_LOOP)
                head = live .and. .false.
                do
                    next = head
                    if (s%var > 0) next = next .or. live
                    call free_block(w, s%b1, next, others .or. live, live)
                    if (all(next .eqv. head)) exit
                    head = next .or. head
                end do
                if (s%var > 0) head = head .or. live
                live = head
            case (S_EXIT)
                live = after
            case (S_SPLINE)
                associate (p => w%h%spline(s%var))
                    call read_it(p%corner)
                    call read_it(p%stride2)
                    call read_it(p%stride3)
                    do j = 1, 3
                        do k = 1, p%orders
                            call read_all(p%w(:, k, j))
                        end do
                    end do
                end associate
            case (S_CALL)
                associate (c => w%h%call(s%var))
                    call read_all(pack(c%scalar, c%whole == 0))
                    do k = 1, w%n_old
                        if (w%g%var(k)%class /= V_ARGUMENT) cycle
                        if (any(c%whole == w%g%var(k)%arg)) live(k) = .true.
                    end do
                end associate
            end select
            if (s%what == 0) cycle
            call read_it(variables_read(w%h, s%e))
            call read_it(variables_read(w%h, s%e2))
        end do

    contains

        subroutine read_all(var)
            integer, intent(in) :: var(:)
            integer :: m

            do m = 1, size(var)
                call read_it(var(m))
            end do
        end subroutine read_all

        impure elemental subroutine read_it(var)
            integer, intent(in) :: var

            if (var <= w%n_old) live(var) = .true.
        end subroutine read_it

    end subroutine free_block

    ! ----------------------------------------------------------------------- names --

    !> A value has the name of the variable that the program keeps it in, unless that is
    !> long. Further values of the same variable follow as x, xb, xc, and the others are
    !> t1, t2. The numbers and letters of the names that are used have no gaps.
    subroutine name_variables(w)
        type(work_t), intent(inout) :: w
        integer, parameter :: LONG_NAME = 16
        logical, allocatable :: used(:)
        character(64), allocatable :: known(:)
        character(:), allocatable :: base, text
        integer :: k, n, others, copy

        allocate (used(w%g%n_var), source=.false.)
        call find_used()
        allocate (known(w%g%n_var + size(w%g%args) + size(w%g%array) + 8))
        known(:8) = [character(64) :: 'lane', 'pick', 'any_lane', 'min', 'max', 'abs', &
            'sqrt', 'lanes']
        n = 8
        do k = 1, size(w%g%args)
            n = n + 1
            known(n) = w%g%args(k)%name
        end do
        do k = 1, size(w%g%array)
            n = n + 1
            known(n) = w%g%array(k)%name
        end do
        others = 0
        do k = 1, w%g%n_var
            associate (v => w%g%var(k))
                if (.not. used(k) .or. v%class == V_ARGUMENT .or. v%class == V_TABLE) cycle
                if (v%array > 0) cycle
                base = trim(v%name)
                if (len(base) > LONG_NAME .and. k > w%n_old) base = ''
                if (len(base) == 0) then
                    do
                        others = others + 1
                        text = 't'//text_of(others)
                        if (all(known(:n) /= text)) exit
                    end do
                else
                    copy = 1
                    text = base
                    do while (any(known(:n) == text))
                        copy = copy + 1
                        text = base//achar(iachar('a') + copy - 1)
                        if (copy > 26) text = base//'x'//text_of(copy)
                    end do
                end if
                n = n + 1
                known(n) = text
                v%name = text
            end associate
        end do

    contains

        subroutine find_used()
            integer :: b, i, m

            do b = 1, w%h%n_block
                do i = 1, w%h%block(b)%n
                    associate (s => w%h%stmt(w%h%block(b)%stmts(i)))
                        if (s%what == 0) cycle
                        if (s%what == S_SET .or. (s%what == S_LOOP .and. s%var > 0)) &
                            used(s%var) = .true.
                        call use_it(variables_read(w%h, s%e))
                        call use_it(variables_read(w%h, s%e2))
                    end associate
                end do
            end do
            do i = 1, size(w%h%spline)
                associate (p => w%h%spline(i))
                    used([p%corner, p%stride2, p%stride3]) = .true.
                    used(reshape(p%w, [size(p%w)])) = .true.
                    used(reshape(p%sums, [size(p%sums)])) = .true.
                end associate
            end do
            do i = 1, size(w%h%call)
                do m = 1, size(w%h%call(i)%scalar)
                    if (w%h%call(i)%whole(m) == 0) used(w%h%call(i)%scalar(m)) = .true.
                end do
            end do
        end subroutine find_used

        impure elemental subroutine use_it(var)
            integer, intent(in) :: var

            used(var) = .true.
        end subroutine use_it

    end subroutine name_variables

    pure function text_of(i) result(text)
        integer, intent(in) :: i
        character(:), allocatable :: text
        character(12) :: line

        write (line, '(i0)') i
        text = trim(line)
    end function text_of

    !> The result without the statements that were dropped.
    subroutine move_result(w, h)
        type(work_t), intent(inout) :: w
        type(flat_t), intent(out) :: h
        integer :: b, i, n

        do b = 1, w%h%n_block
            n = 0
            do i = 1, w%h%block(b)%n
                associate (id => w%h%block(b)%stmts(i))
                    if (w%h%stmt(id)%what == 0) cycle
                    n = n + 1
                    w%h%block(b)%stmts(n) = id
                end associate
            end do
            w%h%block(b)%n = n
        end do
        h = w%h
        h%array = w%g%array
        h%source = w%g%source
        h%leaf = w%g%leaf
        h%var = w%g%var
        h%n_var = w%g%n_var
    end subroutine move_result

end module fortgen_program_optimize

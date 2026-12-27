module steps_program
    ! A kernel program with every construct of the language. The test compiles this file
    ! as it is and compares it with the code that is generated from it.
    use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, i8 => int64
    use bspline_reference
    implicit none

    integer, parameter :: wp = sp
    integer, parameter :: PLAIN = 0, CURVED = 1
    real(dp), parameter :: PERIOD = 0.75_dp

    type :: table_t
        real(sp), pointer :: nodes(:)
        real(dp), pointer :: rows(:)
        real(dp) :: inv_h
        integer :: points(3), row_count
    end type table_t

    type :: state_t
        real(dp) :: x(3)
        real(sp) :: y(2), past(3, 2)
        integer :: history
        integer(i8) :: id
    end type state_t

contains

    pure function square(x) result(y)
        real(wp), intent(in) :: x
        real(wp) :: y

        y = x*x
    end function square

    pure subroutine weights(t, w, d)
        real(wp), intent(in) :: t
        real(wp), intent(out) :: w(4), d(4)
        real(wp) :: u, t2, u2, half

        u = 1.0_wp - t
        t2 = t*t
        u2 = u*u
        half = 0.5_wp
        w(1) = u2*u/6.0_wp
        w(2) = 2.0_wp/3.0_wp - half*t2*(2.0_wp - t)
        w(3) = 2.0_wp/3.0_wp - half*u2*(2.0_wp - u)
        w(4) = t2*t/6.0_wp
        d(1) = -half*u2
        d(2) = t*(1.5_wp*t - 2.0_wp)
        d(3) = -u*(1.5_wp*u - 2.0_wp)
        d(4) = half*t2
    end subroutine weights

    pure subroutine curvatures(t, e)
        real(wp), intent(in) :: t
        real(wp), intent(out) :: e(4)

        e(1) = 1.0_wp - t
        e(2) = 3.0_wp*t - 2.0_wp
        e(3) = 1.0_wp - 3.0_wp*t
        e(4) = t
    end subroutine curvatures

    !> The nq quantities at x with gradient, and with orders = 3 a sum of all curvatures.
    pure subroutine evaluate(nq, orders, t, x, y, dy, bend)
        integer, intent(in) :: nq, orders
        type(table_t), intent(in) :: t
        real(dp), intent(in) :: x(3)
        real(wp), intent(out) :: y(nq), dy(3, nq), bend
        real(wp) :: w(4, orders, 3), sums(nq, 6*orders - 8)
        real(dp) :: at
        integer :: cell(3), j, q

        do j = 1, 3
            at = (x(j) - floor(x(j)/PERIOD)*PERIOD)*t%inv_h
            cell(j) = max(0, min(t%points(j) - 4, int(at)))
            call weights(real(at - real(cell(j), dp), wp), w(:, 1, j), w(:, 2, j))
            if (orders == 3) call curvatures(real(at - real(cell(j), dp), wp), w(:, 3, j))
        end do
        call bspline_sums(t%nodes, nq*(cell(1) + t%points(1)*(cell(2) + &
            t%points(2)*cell(3))), nq*t%points(1), nq*t%points(1)*t%points(2), w, sums)
        bend = 0.0_wp
        do q = 1, nq
            y(q) = sums(q, 1)
            dy(:, q) = sums(q, 2:4)*real(t%inv_h, wp)
            if (orders == 3) bend = bend + dot_product(sums(q, 5:10), &
                [1.0_wp, 0.5_wp, 0.25_wp, 1.0_wp, 0.5_wp, 1.0_wp])
        end do
    end subroutine evaluate

    !> Long enough that two calls share one copy, which may leave `peak` alone.
    pure subroutine relax(t, s, rate, v, peak)
        type(table_t), intent(in) :: t
        type(state_t), intent(inout) :: s
        real(wp), intent(in) :: rate
        real(wp), intent(inout) :: v(3), peak
        integer :: k, j

        do k = 1, 12
            do j = 1, 3
                v(j) = v(j) + rate*(v(merge(1, j + 1, j == 3)) - v(j))
                s%past(j, 1) = s%past(j, 1)*0.75_sp + real(v(j), sp)
            end do
            if (v(1) > v(2)) s%history = s%history + 1
            if (v(1) > v(3) + 0.1_wp) peak = v(1)
        end do
        s%y(2) = s%y(2) + real(t%rows(1), sp)
    end subroutine relax

    !> Called as an instance of its own.
    pure subroutine kick(s, seed, take, size_of_kick)
        type(state_t), intent(inout) :: s
        integer(i8), intent(in) :: seed
        logical, intent(in) :: take
        real(sp), intent(out) :: size_of_kick
        integer(i8) :: bits

        size_of_kick = 0.0_sp
        if (take) then
            bits = ieor(s%id*6364136223846793005_i8, seed)
            bits = ieor(bits, shiftr(bits, 30))
            s%id = iand(bits, 1048575_i8)
            size_of_kick = real(s%id, sp)/1048576.0_sp
        end if
    end subroutine kick

    !> One step, which marker by marker takes other branches and other numbers of turns.
    !> The rows are read only where the position is valid.
    pure subroutine step(kind, t, s, take, good)
        integer, intent(in) :: kind
        type(table_t), intent(in) :: t
        type(state_t), intent(inout) :: s
        logical, intent(in) :: take
        logical, intent(out) :: good
        real(wp) :: y(2 - kind), dy(3, 2 - kind), bend, before, root, next, change, v(3), &
            low, high, rate, peak
        real(sp) :: kicked
        real(dp) :: held
        integer(i8) :: seed
        integer :: turn, cell, j, stage

        good = .false.
        cell = int(s%x(1)*real(t%row_count, dp)/200.0_dp + 0.5_dp*real(t%row_count, dp))
        ! Read in one branch and used in another, never without a valid position.
        if (s%x(1) > -100.0_dp) s%y(1) = s%y(1) + real(t%rows(cell + 1), sp)
        low = 0.25_wp
        if (s%x(1) > -100.0_dp) low = real(t%rows(cell + 1), wp)
        s%y(2) = s%y(2) + real(low, sp)
        if (take .and. s%x(1) > -100.0_dp) then
            high = real(t%rows(cell + 2), wp)
            if (s%history >= 2) then
                root = 2.0_wp*real(s%past(1, 1), wp) - real(s%past(1, 2), wp)
            else
                root = 1.0_wp
                if (s%history == 1) root = real(s%past(1, 1), wp)
            end if
            root = max(0.5_wp, min(4.0_wp, abs(root)))
            before = root
            do turn = 1, 9
                change = (square(root) - (2.0_wp + low))/(2.0_wp*root)
                if (turn == 1 .and. change > high) exit
                ! The old root is needed when the next one is known.
                next = root - change
                if (next < root - 0.05_wp) before = root
                root = next
                if (abs(change) < 1.0e-3_wp) then
                    good = .true.
                    exit
                end if
            end do
            held = s%x(2)
            ! Too long for a copy per turn, so the loop stays.
            do stage = 1, 3
                call evaluate(2 - kind, 2 + kind, t, s%x, y, dy, bend)
                s%x(2) = s%x(2) + real(merge(0.5_wp, 1.0_wp, stage < 3)*y(1), dp)*0.125_dp
            end do
            ! The same rows for all lanes, which need them only here.
            do turn = 2, t%row_count/4
                s%y(2) = s%y(2) + 0.01_sp*real(turn, sp)*real(t%rows(turn), sp)
            end do
            v = dy(:, 1) + root
            if (kind == CURVED) s%x(3) = s%x(3) - real(bend, dp)*0.01_dp
            if (kind == PLAIN) s%x(3) = s%x(3) + real(sqrt(square(y(2 - kind)) + 1.0_wp), dp)
            rate = 0.25_wp*low
            peak = 0.5_wp*rate
            call relax(t, s, rate, v, peak)
            if (.not. good) call relax(t, s, rate, v, peak)
            s%x(1) = held + real(v(1) + 0.1_wp*(before + peak), dp)
            do j = 1, 3
                s%past(j, 2) = s%past(j, 1)
                s%past(j, 1) = real(v(j), sp)
            end do
        end if
        seed = int(s%history, i8) + 977_i8
        call kick(s, seed, good, kicked)
        s%y(1) = s%y(1) + kicked
        if (.not. take .or. kicked > 0.5_sp) s%y(2) = -s%y(2)
    end subroutine step

end module steps_program

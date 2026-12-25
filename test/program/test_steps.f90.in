module steps_types
    use, intrinsic :: iso_c_binding, only: c_ptr
    use, intrinsic :: iso_fortran_env, only: sp => real32, dp => real64, i8 => int64, int32
    implicit none
    integer, parameter :: lanes = 8
    include 'steps_types.inc'
end module steps_types

module steps_lanes
    use, intrinsic :: iso_c_binding, only: c_f_pointer
    use steps_types
    implicit none
    include 'steps_lanes.inc'
end module steps_lanes

program test_steps
    !! The generated steps against the program that they come from, marker by marker.
    use, intrinsic :: iso_c_binding, only: c_loc, c_int
    use steps_types
    use steps_lanes, only: step_plain, step_curved
    use steps_program, only: step, table_0 => table_t, state_0 => state_t
    implicit none

    interface
        subroutine step_on_host(kind, t, s, take, good) bind(c)
            import :: c_int, table_t, state_t
            integer(c_int), value :: kind, take
            type(table_t), intent(in) :: t
            type(state_t), intent(inout) :: s
            integer(c_int), intent(out) :: good
        end subroutine step_on_host
    end interface

    integer, parameter :: POINTS(3) = [7, 6, 5], ROWS = 40, STEPS = 6
    ! A step has some hundred operations in single precision.
    real(dp), parameter :: TOLERANCE = 200.0_dp*epsilon(1.0_sp)
    real(sp), target :: nodes(2*product(POINTS))
    real(dp), target :: row(ROWS + 2)
    type(table_0) :: t_0
    type(table_t) :: t
    type(state_0) :: s_0(lanes)
    type(state_t_lanes) :: s
    type(state_t) :: s_1(lanes)
    logical :: good_0(lanes)
    integer(int32) :: take(lanes), good(lanes)
    integer(c_int) :: good_1
    integer :: k, kind, turn, lane, n_good, n_exit, n_idle

    nodes = [(real(sin(1.7_dp*k) + 0.3_dp*cos(0.37_dp*k*k), sp), k=1, size(nodes))]
    row = [(0.4_dp + 0.3_dp*sin(0.9_dp*k), k=1, size(row))]
    t_0%nodes => nodes
    t_0%rows => row
    t_0%inv_h = 4.0_dp
    t_0%points = POINTS
    t_0%row_count = ROWS
    t%nodes = c_loc(nodes)
    t%rows = c_loc(row)
    t%inv_h = t_0%inv_h
    t%points = POINTS
    t%row_count = ROWS
    n_good = 0
    n_exit = 0
    n_idle = 0
    do kind = 0, 1
        call start()
        do turn = 1, STEPS
            take = -1
            take(1 + modulo(turn, lanes)) = 0
            do lane = 1, lanes
                call step(kind, t_0, s_0(lane), take(lane) /= 0, good_0(lane))
                call step_on_host(int(kind, c_int), t, s_1(lane), merge(1, 0, take(lane) /= 0), &
                    good_1)
                call require((good_1 /= 0) .eqv. good_0(lane), 'result of the device')
                call compare_device(lane)
            end do
            if (kind == 0) then
                call step_plain(t, s, take, good)
            else
                call step_curved(t, s, take, good)
            end if
            do lane = 1, lanes
                call require((good(lane) /= 0) .eqv. good_0(lane), 'result of the lanes')
                call compare_lane(lane)
            end do
            n_good = n_good + count(good_0)
            n_exit = n_exit + count(.not. good_0 .and. take /= 0 .and. s_0%x(1) > -100.0_dp)
            n_idle = n_idle + count(take == 0)
        end do
    end do
    ! The lanes of one call differ in all these ways.
    call require(n_good > 0 .and. n_exit > 0 .and. n_idle > 0, 'a branch is not taken')

contains

    subroutine start()
        integer :: i

        do i = 1, lanes
            s_0(i)%x = [-1.9_dp + 0.7_dp*i, 0.31_dp*i, -0.23_dp*i]
            ! The row of this one is far outside of the table.
            if (i == 3) s_0(i)%x(1) = -1.0e9_dp
            s_0(i)%y = [0.0_sp, 1.0_sp]
            s_0(i)%past = reshape([1.5_sp, 0.2_sp, 0.3_sp, 1.1_sp, 0.5_sp, 0.6_sp], [3, 2])*i
            s_0(i)%history = modulo(i, 4)
            s_0(i)%id = 1000003_i8*i
            s_1(i) = state_t(s_0(i)%x, s_0(i)%y, s_0(i)%past, s_0(i)%history, s_0(i)%id)
            s%x(i, :) = s_0(i)%x
            s%y(i, :) = s_0(i)%y
            s%past(i, :, :) = s_0(i)%past
            s%history(i) = s_0(i)%history
            s%id(i) = s_0(i)%id
        end do
    end subroutine start

    subroutine compare_device(i)
        integer, intent(in) :: i

        call close_to(s_1(i)%x, s_0(i)%x, 'x of the device')
        call close_to(real(s_1(i)%y, dp), real(s_0(i)%y, dp), 'y of the device')
        call close_to(real(reshape(s_1(i)%past, [6]), dp), &
            real(reshape(s_0(i)%past, [6]), dp), 'past of the device')
        call require(s_1(i)%history == s_0(i)%history, 'history of the device')
        call require(s_1(i)%id == s_0(i)%id, 'id of the device')
        ! Every step starts from the same state.
        s_1(i) = state_t(s_0(i)%x, s_0(i)%y, s_0(i)%past, s_0(i)%history, s_0(i)%id)
    end subroutine compare_device

    subroutine compare_lane(i)
        integer, intent(in) :: i

        call close_to(s%x(i, :), s_0(i)%x, 'x of the lanes')
        call close_to(real(s%y(i, :), dp), real(s_0(i)%y, dp), 'y of the lanes')
        call close_to(real(reshape(s%past(i, :, :), [6]), dp), &
            real(reshape(s_0(i)%past, [6]), dp), 'past of the lanes')
        call require(s%history(i) == s_0(i)%history, 'history of the lanes')
        call require(s%id(i) == s_0(i)%id, 'id of the lanes')
        s%x(i, :) = s_0(i)%x
        s%y(i, :) = s_0(i)%y
        s%past(i, :, :) = s_0(i)%past
    end subroutine compare_lane

    subroutine close_to(a, b, what)
        real(dp), intent(in) :: a(:), b(:)
        character(*), intent(in) :: what

        if (all(abs(a - b) <= TOLERANCE*max(1.0_dp, abs(b)))) return
        write (*, '(a, 2i3, 6es24.15)') what, kind, turn, a, b
        error stop 1
    end subroutine close_to

    subroutine require(condition, what)
        logical, intent(in) :: condition
        character(*), intent(in) :: what

        if (condition) return
        write (*, '(a, 2i3)') what, kind, turn
        error stop 1
    end subroutine require

end program test_steps

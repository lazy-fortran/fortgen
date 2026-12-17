program test_fortad_rule
    !! The routines of `fortgen-codegen fortad-rule` for warp_grad.fgir,
    !! compiled with the emitted primal: the tangent against central
    !! differences of the primal, the adjoint identity
    !! <w, J v> = <J^T w, v> between tangent and adjoint, and that the
    !! adjoint adds to the input adjoints rather than overwriting them.
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    interface
        subroutine warp_grad(x, y, g, h)
            import real64
            real(real64), intent(in) :: x, y
            real(real64), intent(out) :: g, h
        end subroutine warp_grad
        subroutine warp_grad_jvp(x, y, x_d, y_d, g_d, h_d)
            import real64
            real(real64), intent(in) :: x, y, x_d, y_d
            real(real64), intent(out) :: g_d, h_d
        end subroutine warp_grad_jvp
        subroutine warp_grad_adjoint(x, y, adj_g, adj_h, adj_x, adj_y)
            import real64
            real(real64), intent(in) :: x, y, adj_g, adj_h
            real(real64), intent(inout) :: adj_x, adj_y
        end subroutine warp_grad_adjoint
    end interface
    real(real64), parameter :: h = 1.0e-6_real64
    real(real64) :: x, y, vx, vy, wg, wh, gd, hd, gp, hp, gm, hm, ax, ay, lhs, rhs
    integer :: i

    do i = 1, 6
        x = -1.25_real64 + 0.5_real64*i
        y = 0.75_real64 - 0.3_real64*i
        vx = cos(real(i, real64))
        vy = sin(real(i, real64)) + 0.5_real64
        wg = 1.0_real64 + 0.1_real64*i
        wh = -0.5_real64 + 0.2_real64*i
        call warp_grad_jvp(x, y, vx, vy, gd, hd)
        call warp_grad(x + h*vx, y + h*vy, gp, hp)
        call warp_grad(x - h*vx, y - h*vy, gm, hm)
        call check(abs(gd - (gp - gm)/(2*h)) <= 1.0e-8_real64*max(1.0_real64, abs(gd)), &
            "tangent of g differs from central differences")
        call check(abs(hd - (hp - hm)/(2*h)) <= 1.0e-8_real64*max(1.0_real64, abs(hd)), &
            "tangent of h differs from central differences")
        ax = 0.0_real64
        ay = 0.0_real64
        call warp_grad_adjoint(x, y, wg, wh, ax, ay)
        lhs = wg*gd + wh*hd
        rhs = ax*vx + ay*vy
        call check(abs(lhs - rhs) <= 1.0e-13_real64*max(1.0_real64, abs(lhs)), &
            "adjoint identity")
        call warp_grad_adjoint(x, y, wg, wh, ax, ay)
        call check(abs(ax*vx + ay*vy - 2*rhs) <= 1.0e-13_real64*max(1.0_real64, abs(rhs)), &
            "adjoint overwrote instead of adding")
    end do
    write(*, "(a)") "test_fortad_rule: all checks passed"

contains

    subroutine check(condition, why)
        logical, intent(in) :: condition
        character(*), intent(in) :: why
        if (.not. condition) then
            write(*, "(a)") "FAIL: "//why
            error stop 1
        end if
    end subroutine check
end program test_fortad_rule

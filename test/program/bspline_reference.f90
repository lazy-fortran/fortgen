module bspline_reference
    ! The sums that a kernel program gets from bspline_sums, by their definition.
    use, intrinsic :: iso_fortran_env, only: sp => real32
    implicit none

contains

    pure subroutine bspline_sums(nodes, corner, stride2, stride3, w, sums)
        real(sp), intent(in) :: nodes(:), w(:, :, :)
        integer, intent(in) :: corner, stride2, stride3
        real(sp), intent(out) :: sums(:, :)
        ! Order of the derivative by x_1, x_2 and x_3 of each result.
        integer, parameter :: ORDERS(3, 10) = reshape([0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, &
            2, 0, 0, 1, 1, 0, 1, 0, 1, 0, 2, 0, 0, 1, 1, 0, 0, 2], [3, 10])
        integer :: i, j, k, q, m, nq, n

        nq = size(sums, 1)
        n = size(w, 1)
        sums = 0.0_sp
        do m = 1, size(sums, 2)
            do k = 1, n
                do j = 1, n
                    do i = 1, n
                        do q = 1, nq
                            sums(q, m) = sums(q, m) + w(i, 1 + ORDERS(1, m), 1)* &
                                w(j, 1 + ORDERS(2, m), 2)*w(k, 1 + ORDERS(3, m), 3)* &
                                nodes(corner + (k - 1)*stride3 + (j - 1)*stride2 + &
                                (i - 1)*nq + q)
                        end do
                    end do
                end do
            end do
        end do
    end subroutine bspline_sums

end module bspline_reference

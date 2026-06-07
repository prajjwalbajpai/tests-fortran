program test_dlasr
    implicit none

    ! Parameters
    integer, parameter :: m = 4
    integer, parameter :: n = 3
    integer :: i, j

    ! DLASR arguments
    character :: side, pivot, direct
    double precision :: A(m,n)
    double precision :: c(m-1), s(m-1)

    ! External LAPACK routine
    external dlasr

    ! Initialize parameters
    side   = 'L'   ! Apply from Left: P * A
    pivot  = 'B'   ! Variable pivot (k, k+1)
    direct = 'B'   ! Forward sequence

    ! Initialize matrix A (column-major layout in Fortran)
    A = reshape( (/ &
        1.0d0, 2.0d0, 3.0d0, 4.0d0, &
        5.0d0, 6.0d0, 7.0d0, 8.0d0, &
        9.0d0,10.0d0,11.0d0,12.0d0  /), (/m,n/) )

    ! Define rotation cosines and sines (non-trivial)
    c(1) = 1.0d0
    s(1) = 0.6d0

    c(2) = 0.7d0
    s(2) = -0.7142857142857143d0

    c(3) = 0.9d0
    s(3) = 0.4358898943540673d0

    ! Call DLASR
    call dlasr(side, pivot, direct, m, n, c, s, A, m)

    ! Print matrix in row-major order
    print *, 'Resulting matrix A (column-major order):'
    do j = 1, n
        do i = 1, m
            write(*,'(F24.16)', advance='no') A(i,j)
        end do
        print *
    end do

end program test_dlasr
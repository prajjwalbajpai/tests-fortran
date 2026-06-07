program test_dlasr
    implicit none

    integer, parameter :: m = 4
    integer, parameter :: n = 3
    integer :: i, j

    character :: side, pivot, direct
    double precision :: A(m,n)
    double precision :: Arow(m*n)
    double precision :: c(n-1), s(n-1)

    external dlasr

    ! Parameters
    side   = 'R'   ! Apply from Right: A * P**T
    pivot  = 'T'   ! Variable pivot
    direct = 'B'   ! Forward sequence

    ! Row-major flat array for JS copy/paste
    Arow = (/ &
        1.0d0,  2.0d0,  3.0d0, &
        4.0d0,  5.0d0,  6.0d0, &
        7.0d0,  8.0d0,  9.0d0, &
        10.0d0, 11.0d0, 12.0d0  /)

    ! Fill Fortran matrix from row-major flat array
    do i = 1, m
        do j = 1, n
            A(i,j) = Arow( ( (i-1) * n ) + j )
        end do
    end do

    ! Rotation parameters
    c(1) = 1.0d0
    s(1) = 0.6d0

    c(2) = 0.7d0
    s(2) = -0.7142857142857143d0

    ! Call DLASR
    call dlasr(side, pivot, direct, m, n, c, s, A, m)

    ! Print matrix in row-major order
    print *, 'Resulting matrix A (row-major order):'
    do i = 1, m
        do j = 1, n
            write(*,'(F24.16)', advance='no') A(i,j)
        end do
        print *
    end do


end program test_dlasr
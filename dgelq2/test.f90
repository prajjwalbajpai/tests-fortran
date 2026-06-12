program test_dgelq2
    implicit none

    ! Parameters
    integer, parameter :: m = 3
    integer, parameter :: n = 4
    integer :: i, j, info

    ! DGELQ2 arguments
    double precision :: A(m,n)
    double precision :: tau(min(m,n))
    double precision :: work(m)

    ! External LAPACK routine
    external dgelq2

    ! ------------------------------------------------------------
    ! Initialize matrix A (column-major layout in Fortran)
    !
    ! 2D view of A:
    !     [ 1.0   2.0   3.0   4.0 ]
    !     [ 5.0   6.0   7.0   8.0 ]
    !     [ 9.0  10.0  11.0  12.0 ]
    !
    ! Stored column-wise:
    ! A = [1,5,9, 2,6,10, 3,7,11, 4,8,12]
    ! ------------------------------------------------------------

    A = reshape( (/ &
        1.0d0, 5.0d0, 9.0d0, &
        2.0d0, 6.0d0,10.0d0, &
        3.0d0, 7.0d0,11.0d0, &
        4.0d0, 8.0d0,12.0d0  /), (/m,n/) )

    ! Call DGELQ2
    call dgelq2(m, n, A, m, tau, work, info)

    ! Print outputs
    print *, 'Resulting matrix A (L + reflectors):'
    do i = 1, m
        do j = 1, n
            write(*,'(F24.16)', advance='no') A(i,j)
        end do
        print *
    end do

    print *
    print *, 'TAU:'
    do i = 1, min(m,n)
        write(*,'(F24.16)') tau(i)
    end do

	 print *
    print *, 'WORK:'
    do i = 1, m
        write(*,'(F24.16)') work(i)
    end do

    print *
    print *, 'INFO:', info

end program test_dgelq2
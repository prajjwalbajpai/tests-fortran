program test_dorglq_blocked
    integer, parameter :: m = 4
    integer, parameter :: n = 6
    integer, parameter :: k = 4
    integer, parameter :: lda = m
    integer, parameter :: lwork = 64

    ! Arguments
    double precision :: a(lda, n)
    double precision :: tau(k)
    double precision :: work(lwork)
    integer :: info
    integer :: i, j

    ! External LAPACK routine
    external dorglq

    ! ------------------------------------------------------------
    ! Test data:
    ! DORGLQ expects the first k rows of A to contain the
    ! reflectors returned by DGELQF.
    ! ------------------------------------------------------------
    a = reshape( (/ &
        1.0d0,  0.2d0, -0.1d0,  0.3d0, &
        0.0d0,  1.0d0,  0.4d0, -0.2d0, &
        0.0d0,  0.0d0,  1.0d0,  0.5d0, &
        0.0d0,  0.0d0,  0.0d0,  1.0d0, &
        0.6d0, -0.3d0,  0.8d0,  0.1d0, &
       -0.4d0,  0.7d0,  0.2d0, -0.5d0  /), (/ lda, n /) )

    tau = (/ 1.2d0, 0.8d0, 1.1d0, 0.95d0 /)

    work = 0.0d0

    print *, 'M:', m
    print *, 'N:', n
    print *, 'K:', k
    print *, 'LWORK:', lwork

    print *
    print *, 'Input matrix A:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    print *
    print *, 'TAU:'
    do i = 1, k
        write(*,'(F30.25)') tau(i)
    end do

    call dorglq(m, n, k, a, lda, tau, work, lwork, info)

    print *
    print *, 'INFO:', info

    print *
    print *, 'Resulting matrix Q:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    print *
    print *, 'WORK:'
    do i = 1, lwork
        write(*,'(F30.25)') work(i)
    end do

end program test_dorglq_blocked
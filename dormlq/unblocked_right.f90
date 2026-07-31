program test_dormlq_right_no_transpose
    implicit none

    integer, parameter :: m = 2
    integer, parameter :: n = 3
    integer, parameter :: k = 1
    integer, parameter :: lda = n
    integer, parameter :: ldc = m
    integer, parameter :: lwork = 64

    character(len=1) :: side
    character(len=1) :: trans

    ! Arguments
    double precision :: a(lda, k)
    double precision :: tau(k)
    double precision :: c(ldc, n)
    double precision :: work(lwork)
    integer :: info
    integer :: i, j

    ! External LAPACK routine
    external dormlq

    ! ------------------------------------------------------------
    ! Test data:
    ! DORMLQ applies Q from an LQ factorization.
    ! For SIDE = 'R', Q acts on the columns of C.
    ! We use a single Householder reflector with
    ! v = [1, 0, 0] and tau = 2, which gives:
    !   H = I - tau * v' * v = diag(-1, 1, 1)
    ! So only the first column of C is negated.
    ! ------------------------------------------------------------

    side = 'R'
    trans = 'N'

    a = reshape( (/ &
        1.0d0, &
        0.0d0, &
        0.0d0  /), (/ lda, k /) )

    tau = (/ 2.0d0 /)

    c = reshape( (/ &
        1.0d0, 2.0d0, &
        3.0d0, 4.0d0, &
        5.0d0, 6.0d0  /), (/ ldc, n /) )

    work = 0.0d0

    print *, 'M:', m
    print *, 'N:', n
    print *, 'K:', k
    print *, 'LWORK:', lwork

    print *
    print *, 'SIDE:', side
    print *, 'TRANS:', trans

    print *
    print *, 'Input matrix A:'
    do i = 1, lda
        do j = 1, k
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    print *
    print *, 'TAU:'
    do i = 1, k
        write(*,'(F30.25)') tau(i)
    end do

    print *
    print *, 'Input matrix C:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') c(i,j)
        end do
        print *
    end do

    call dormlq(side, trans, m, n, k, a, lda, tau, c, ldc, work, lwork, info)

    print *
    print *, 'INFO:', info

    print *
    print *, 'Resulting matrix C:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') c(i,j)
        end do
        print *
    end do

    print *
    print *, 'WORK:'
    do i = 1, lwork
        write(*,'(F30.25)') work(i)
    end do

end program test_dormlq_right_no_transpose

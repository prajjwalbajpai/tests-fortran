program test_dgebd2
    implicit none

    external dgebd2

    ! Parameters
    integer, parameter :: m = 3
    integer, parameter :: n = 4
    integer, parameter :: lda = m
    integer, parameter :: k = min(m, n)

    ! Arguments
    double precision :: a(lda, n)
    double precision :: d(k)
    double precision :: e(k-1)
    double precision :: tauq(k)
    double precision :: taup(k)
    double precision :: work(max(m, n))

    integer :: info
    integer :: i, j

    ! ------------------------------------------------------------
    ! Test matrix:
    !   M = 3, N = 4
    !   A is stored column-wise in Fortran order.
    ! ------------------------------------------------------------
    a = reshape( (/ &
         1.0d0, 4.0d0, 7.0d0, &
         10.0d0, 2.0d0, 5.0d0, &
         8.0d0, 11.0d0, 3.0d0, &
         6.0d0, 9.0d0, 12.0d0  /), (/ lda, n /) )

    d = 0.0d0
    e = 0.0d0
    tauq = 0.0d0
    taup = 0.0d0
    work = 0.0d0
    info = 0

    print *, 'M:', m
    print *, 'N:', n
    print *
    print *, 'A before DGEBD2:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    call dgebd2(m, n, a, lda, d, e, tauq, taup, work, info)

    print *
    print *, 'A after DGEBD2:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    print *
    print *, 'D:'
    do i = 1, k
        write(*,'(ES25.17E3)') d(i)
    end do

    print *
    print *, 'E:'
    do i = 1, k-1
        write(*,'(ES25.17E3)') e(i)
    end do

    print *
    print *, 'TAUQ:'
    do i = 1, k
        write(*,'(ES25.17E3)') tauq(i)
    end do

    print *
    print *, 'TAUP:'
    do i = 1, k
        write(*,'(ES25.17E3)') taup(i)
    end do

    print *
    print *, 'WORK:'
    do i = 1, max(m, n)
        write(*,'(ES25.17E3)') work(i)
    end do

    print *
    print *, 'INFO:', info

end program test_dgebd2
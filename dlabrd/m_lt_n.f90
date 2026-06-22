program test_dlabrd_lower
    implicit none

    external dlabrd

    ! Parameters
    integer, parameter :: m = 5
    integer, parameter :: n = 6
    integer, parameter :: nb = 2
    integer, parameter :: lda = m
    integer, parameter :: ldx = m
    integer, parameter :: ldy = n

    ! Arguments
    double precision :: a(lda, n)
    double precision :: d(nb)
    double precision :: e(nb)
    double precision :: tauq(nb)
    double precision :: taup(nb)
    double precision :: x(ldx, nb)
    double precision :: y(ldy, nb)

    integer :: i, j

    ! ------------------------------------------------------------
    ! Lower bidiagonal case:
    !   M < N
    !   DLABRD reduces the first NB rows/columns of A.
    !
    ! A is stored column-wise in Fortran order.
    ! ------------------------------------------------------------
    a = reshape( (/ &
         2.0d0, -1.0d0,  3.5d0,  0.0d0,  1.2d0, &
         4.0d0,  5.5d0, -2.0d0,  0.25d0, -3.0d0, &
         6.0d0, -4.5d0,  7.1d0, -1.1d0,  2.2d0, &
        -5.0d0,  1.0d0,  0.75d0,  4.4d0, -6.6d0, &
         8.0d0, -2.2d0,  3.3d0, -4.4d0,  5.5d0, &
        -7.0d0,  6.1d0, -8.2d0,  9.3d0, -1.4d0  /), (/ lda, n /) )

    d = 0.0d0
    e = 0.0d0
    tauq = 0.0d0
    taup = 0.0d0
    x = 0.0d0
    y = 0.0d0

    print *, 'M:', m
    print *, 'N:', n
    print *, 'NB:', nb
    print *
    print *, 'A before DLABRD:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    call dlabrd(m, n, nb, a, lda, d, e, tauq, taup, x, ldx, y, ldy)

    print *
    print *, 'A after DLABRD:'
    do i = 1, m
        do j = 1, n
            write(*,'(ES25.17E3)', advance='no') a(i,j)
        end do
        print *
    end do

    print *
    print *, 'D:'
    do i = 1, nb
        write(*,'(ES25.17E3)') d(i)
    end do

    print *
    print *, 'E:'
    do i = 1, nb
        write(*,'(ES25.17E3)') e(i)
    end do

    print *
    print *, 'TAUQ:'
    do i = 1, nb
        write(*,'(ES25.17E3)') tauq(i)
    end do

    print *
    print *, 'TAUP:'
    do i = 1, nb
        write(*,'(ES25.17E3)') taup(i)
    end do

    print *
    print *, 'X:'
    do i = 1, ldx
        do j = 1, nb
            write(*,'(ES25.17E3)', advance='no') x(i,j)
        end do
        print *
    end do

    print *
    print *, 'Y:'
    do i = 1, ldy
        do j = 1, nb
            write(*,'(ES25.17E3)', advance='no') y(i,j)
        end do
        print *
    end do

end program test_dlabrd_lower
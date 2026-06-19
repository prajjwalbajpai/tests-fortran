program test_dlarft_qr
    implicit none

    ! Parameters
    integer, parameter :: n = 5
    integer, parameter :: k = 3
    integer, parameter :: ldv = n
    integer, parameter :: ldt = k

    ! Arguments
    character(len=1) :: direct
    character(len=1) :: storev
    double precision :: v(ldv, k)
    double precision :: tau(k)
    double precision :: t(ldt, k)
    integer :: i, j

    external dlarft

    ! ------------------------------------------------------------
    ! QR case:
    !   DIRECT = 'F'
    !   STOREV = 'C'
    !
    ! V is stored column-wise. The implied unit diagonal is in the
    ! upper triangular k-by-k block.
    !
    ! Matrix view (n = 5, k = 3):
    !     [ 1.0   0.0   0.0 ]
    !     [ 0.1   1.0   0.0 ]
    !     [ 0.2   0.5   1.0 ]
    !     [ 0.3   0.6   0.8 ]
    !     [ 0.4   0.7   0.9 ]
    ! ------------------------------------------------------------

    direct = 'F'
    storev = 'C'

    v = reshape( (/ &
        1.0d0, 0.1d0, 0.2d0, 0.3d0, 0.4d0, &
        0.0d0, 1.0d0, 0.5d0, 0.6d0, 0.7d0, &
        0.0d0, 0.0d0, 1.0d0, 0.8d0, 0.9d0  /), (/ ldv, k /) )

    tau = (/ 1.1d0, 0.8d0, 1.4d0 /)
    t = 0.0d0

    call dlarft(direct, storev, n, k, v, ldv, tau, t, ldt)

    print *, 'DIRECT:', direct
    print *, 'STOREV:', storev
    print *
    print *, 'V:'
    do i = 1, ldv
        do j = 1, k
            write(*,'(ES25.17E3)', advance='no') v(i,j)
        end do
        print *
    end do

    print *
    print *, 'TAU:'
    do i = 1, k
        write(*,'(F30.25)') tau(i)
    end do

    print *
    print *, 'Resulting matrix T:'
    do i = 1, k
        do j = 1, k
            write(*,'(ES25.17E3)', advance='no') t(i,j)
        end do
        print *
    end do
end program test_dlarft_qr
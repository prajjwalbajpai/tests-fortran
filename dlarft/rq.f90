program test_dlarft_rq
    implicit none

    ! Parameters
    integer, parameter :: n = 5
    integer, parameter :: k = 3
    integer, parameter :: ldv = k
    integer, parameter :: ldt = k

    ! Arguments
    character(len=1) :: direct
    character(len=1) :: storev
    double precision :: v(ldv, n)
    double precision :: tau(k)
    double precision :: t(ldt, k)
    integer :: i, j

    external dlarft

    ! ------------------------------------------------------------
    ! RQ case:
    !   DIRECT = 'B'
    !   STOREV = 'R'
    !
    ! V is stored row-wise. The implied unit diagonal is on the
    ! right side of each reflector row.
    !
    ! Matrix view (k = 3, n = 5):
    !     [ 0.25   0.25   1.0   0.0   0.0 ]
    !     [ -0.4   -0.4  -0.4   1.0   0.0 ]
    !     [ 0.6    0.6    0.6   0.6   1.0 ]
    ! ------------------------------------------------------------

    direct = 'B'
    storev = 'R'

    v = reshape( (/ &
        0.25d0, -0.4d0, 0.6d0, &
        0.25d0, -0.4d0, 0.6d0, &
        1.0d0,  -0.4d0, 0.6d0, &
        0.0d0,   1.0d0, 0.6d0, &
        0.0d0,   0.0d0, 1.0d0  /), (/ ldv, n /) )

    tau = (/ 1.25d0, 0.75d0, 1.1d0 /)
    t = 0.0d0

    call dlarft(direct, storev, n, k, v, ldv, tau, t, ldt)

    print *, 'DIRECT:', direct
    print *, 'STOREV:', storev
    print *
    print *, 'V:'
    do i = 1, ldv
        do j = 1, n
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
end program test_dlarft_rq
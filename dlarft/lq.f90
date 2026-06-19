program test_dlarft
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

    ! External LAPACK routine
    external dlarft

    ! ------------------------------------------------------------
    ! Forward / row-storage case (LQ-style):
    !
    ! DIRECT = 'F'
    ! STOREV = 'R'
    !
    ! V is stored row-wise, with unit diagonal entries implied:
    !
    !     [ 1.0   0.2   0.3  -0.4   0.5 ]
    !     [ 0.0   1.0  -0.6   0.7  -0.8 ]
    !     [ 0.0   0.0   1.0   0.9   1.1 ]
    !
    ! T will be overwritten by DLARFT.
    ! ------------------------------------------------------------

    direct = 'F'
    storev = 'R'

    v = reshape( (/ &
        1.0d0, 0.0d0, 0.0d0, &
        0.2d0, 1.0d0, 0.0d0, &
        0.3d0,-0.6d0, 1.0d0, &
       -0.4d0, 0.7d0, 0.9d0, &
        0.5d0,-0.8d0, 1.1d0  /), (/ ldv, n /) )

    tau = (/ 1.2d0, 0.7d0, 1.5d0 /)

    t = 0.0d0

    ! Call DLARFT
    call dlarft(direct, storev, n, k, v, ldv, tau, t, ldt)

    ! Print inputs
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

    ! Print output T
    print *
    print *, 'Resulting matrix T:'
    do i = 1, k
        do j = 1, k
            write(*,'(ES25.17E3)', advance='no') t(i,j)
        end do
        print *
    end do

end program test_dlarft
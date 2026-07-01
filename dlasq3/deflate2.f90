program test_dlasq3
    implicit none

    external dlasq3

    ! Parameters
    integer, parameter :: n = 4

    ! Arguments
    integer :: i0
    integer :: n0
    integer :: pp
    logical :: ieee

    double precision :: z(4*n)

    double precision :: dmin
    double precision :: sigma
    double precision :: desig
    double precision :: qmax

    integer :: nfail
    integer :: iter
    integer :: ndiv
    integer :: ttype

    double precision :: dmin1
    double precision :: dmin2
    double precision :: dn
    double precision :: dn1
    double precision :: dn2
    double precision :: g
    double precision :: tau

    integer :: i

    ! ------------------------------------------------------------
    ! Test data:
    ! Corresponds to a synthetic qd array with positive entries.
    ! ------------------------------------------------------------

i0 = 1
n0 = 2
pp = 1
ieee = .true.

z = (/ &
    25.0d0, 1.5d0, 16.0d0, 2.0d0, &
    12.0d0, 1.0d0,  8.0d0, 1.2d0, &
     6.0d0, 0.8d0,  4.0d0, 0.5d0, &
     2.0d0, 0.2d0,  1.0d0, 0.0d0 /)

dmin  = -0.05d0
sigma = 0.15d0
desig = 0.10d0
qmax  = 25.0d0
nfail = 0
iter  = 2
ndiv  = 4
ttype = -6
dmin1 = 0.12d0
dmin2 = 0.08d0
dn    = 0.60d0
dn1   = 0.40d0
dn2   = 0.20d0
g     = 0.25d0
tau   = 0.05d0

    print *, 'Z before DLASQ3:'
    do i = 1, 4*n
        write(*,'(ES25.17E3)') z(i)
    end do

    print *
    print *, 'OUT before DLASQ3:'
    print '(A,ES25.17E3)', 'DMIN  = ', dmin
    print '(A,ES25.17E3)', 'SIGMA = ', sigma
    print '(A,ES25.17E3)', 'DESIG = ', desig
    print '(A,ES25.17E3)', 'QMAX  = ', qmax
    print '(A,I0)',        'NFAIL = ', nfail
    print '(A,I0)',        'ITER  = ', iter
    print '(A,I0)',        'NDIV  = ', ndiv
    print '(A,I0)',        'TTYPE = ', ttype
    print '(A,ES25.17E3)', 'DMIN1 = ', dmin1
    print '(A,ES25.17E3)', 'DMIN2 = ', dmin2
    print '(A,ES25.17E3)', 'DN    = ', dn
    print '(A,ES25.17E3)', 'DN1   = ', dn1
    print '(A,ES25.17E3)', 'DN2   = ', dn2
    print '(A,ES25.17E3)', 'G     = ', g
    print '(A,ES25.17E3)', 'TAU   = ', tau

    call dlasq3( i0, n0, z, pp, dmin, sigma, desig, qmax, &
                 nfail, iter, ndiv, ieee, ttype, dmin1, &
                 dmin2, dn, dn1, dn2, g, tau )

    print *
    print *, 'Z after DLASQ3:'
    do i = 1, 4*n
        write(*,'(ES25.17E3)') z(i)
    end do

    print *
    print *, 'OUT after DLASQ3:'
    print '(A,ES25.17E3)', 'DMIN  = ', dmin
    print '(A,ES25.17E3)', 'SIGMA = ', sigma
    print '(A,ES25.17E3)', 'DESIG = ', desig
    print '(A,ES25.17E3)', 'QMAX  = ', qmax
    print '(A,I0)',        'NFAIL = ', nfail
    print '(A,I0)',        'ITER  = ', iter
    print '(A,I0)',        'NDIV  = ', ndiv
    print '(A,I0)',        'TTYPE = ', ttype
    print '(A,ES25.17E3)', 'DMIN1 = ', dmin1
    print '(A,ES25.17E3)', 'DMIN2 = ', dmin2
    print '(A,ES25.17E3)', 'DN    = ', dn
    print '(A,ES25.17E3)', 'DN1   = ', dn1
    print '(A,ES25.17E3)', 'DN2   = ', dn2
    print '(A,ES25.17E3)', 'G     = ', g
    print '(A,ES25.17E3)', 'TAU   = ', tau

end program test_dlasq3
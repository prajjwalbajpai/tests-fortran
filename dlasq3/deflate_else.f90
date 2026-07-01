program test_dlasq3
    implicit none

    external dlasq3

    integer, parameter :: n = 4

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

    ! Test: Trigger else branch of first deflation check
    ! Z[10] = 0 makes the E(N0-1) check fail, causing 1-eigenvalue deflation

i0 = 1
n0 = 4
pp = 0
ieee = .true.

z = (/ &
    100.0d0, 4.0d0, 81.0d0, 3.0d0, &
     64.0d0, 2.5d0, 49.0d0, 2.0d0, &
     36.0d0, 1.5d0,  0.0d0, 1.0d0, &
     16.0d0, 0.5d0,  9.0d0, 0.0d0 /)

dmin  = 0.0d0
sigma = 0.0d0
desig = 0.0d0
qmax  = 0.0d0
nfail = 0
iter  = 0
ndiv  = 0
ttype = 0
dmin1 = 0.0d0
dmin2 = 0.0d0
dn    = 0.0d0
dn1   = 0.0d0
dn2   = 0.0d0
g     = 0.0d0
tau   = 0.0d0

    print *, 'Z after DLASQ3:'
    call dlasq3( i0, n0, z, pp, dmin, sigma, desig, qmax, &
                 nfail, iter, ndiv, ieee, ttype, dmin1, &
                 dmin2, dn, dn1, dn2, g, tau )
    do i = 1, 4*n
        write(*,'(ES25.17E3)') z(i)
    end do

    print *, 'OUT after DLASQ3:'
    write(*,'(ES25.17E3)') dmin
    write(*,'(ES25.17E3)') sigma
    write(*,'(ES25.17E3)') desig
    write(*,'(ES25.17E3)') qmax
    write(*,'(I0)') nfail
    write(*,'(I0)') iter
    write(*,'(I0)') ndiv
    write(*,'(I0)') ttype
    write(*,'(ES25.17E3)') dmin1
    write(*,'(ES25.17E3)') dmin2
    write(*,'(ES25.17E3)') dn
    write(*,'(ES25.17E3)') dn1
    write(*,'(ES25.17E3)') dn2
    write(*,'(ES25.17E3)') g
    write(*,'(ES25.17E3)') tau

end program test_dlasq3

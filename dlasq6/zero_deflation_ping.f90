program test_dlasq6_ping
  implicit none

  integer :: i0, n0, pp
  double precision :: dmin, dmin1, dmin2
  double precision :: dn, dnm1, dnm2
  double precision, dimension(16) :: z

  i0 = 1
  n0 = 4
  pp = 0

  z = (/ &
    0.0d0, 0.0d0, &
    0.0d0, 0.0d0, &
    5.0d0, 0.0d0, &
    0.0d0, 0.0d0, &
    0.0d0, 0.0d0, &
    0.0d0, 0.0d0, &
    7.0d0, 0.0d0, &
    0.0d0, 0.0d0  &
  /)

  call dlasq6(i0, n0, z, pp, dmin, dmin1, dmin2, dn, dnm1, dnm2)

  print *, "dmin  =", dmin
  print *, "dmin1 =", dmin1
  print *, "dmin2 =", dmin2
  print *, "dn    =", dn
  print *, "dnm1  =", dnm1
  print *, "dnm2  =", dnm2
end program test_dlasq6_ping
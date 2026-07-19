program test_dlasq5_regression
  implicit none

  integer :: i0, n0, pp, j
  logical :: ieee
  double precision :: tau, sigma, eps
  double precision :: dmin, dmin1, dmin2
  double precision :: dn, dnm1, dnm2
  double precision, dimension(20) :: z

  i0 = 1
  n0 = 5
  pp = 0
  tau = 0.1d0
  sigma = 0.0d0
  ieee = .false.
  eps = 2.220446049250313d-16

  z = (/ &
    5.0d0, 0.0d0, &
    7.0d0, 0.0d0, &
    9.0d0, 0.0d0, &
    3.0d0, 0.0d0, &
    11.0d0, 0.0d0, &
    4.0d0, 0.0d0, &
    20.0d0, 0.0d0, &
    0.0d0, 0.0d0, &
    0.0d0, 0.0d0, &
    0.0d0, 0.0d0   &
  /)

  call dlasq5(i0, n0, z, pp, tau, sigma, dmin, dmin1, dmin2, dn, dnm1, dnm2, ieee, eps)

  do j = 1, 20
    write(*, '(ES25.17E3)', advance='no') z(j)
  end do
  print *

  print *, "dmin  =", dmin
  print *, "dmin1 =", dmin1
  print *, "dmin2 =", dmin2
  print *, "dn    =", dn
  print *, "dnm1  =", dnm1
  print *, "dnm2  =", dnm2

end program test_dlasq5_regression

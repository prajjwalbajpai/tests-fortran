program test_tc2
  implicit none
  double precision, dimension(16) :: z
  double precision :: tau, g
  integer :: ttype
  z = (/ 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d-4, 0.0d0, 1.0d-4, 0.0d0, 1.0d-4, 0.0d0, 1.0d-4, 0.0d0, 0.0d0, 0.0d0 /)
  g = 0.0d0
  call dlasq4(1, 4, z, 0, 4, 1d-5, 1d-5, 1.0d0, &
              1d-5, 1d-5, 0.5d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
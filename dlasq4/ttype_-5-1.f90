program test_tc12
  implicit none
  double precision, dimension(16) :: z
  double precision :: tau, g
  integer :: ttype
z = (/ 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 0.0d0, 0.0d0 /)
  g = 0.0d0
  call dlasq4(3, 4, z, 0, 4, 0.5d0, 0.3d0, 0.1d0, &
              0.3d0, 0.4d0, 0.5d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
program test_tc16
  implicit none
  double precision, dimension(20) :: z
  double precision :: tau, g
  integer :: ttype
z = (/ 1.0d0, 0.0d0, 0.1d0, 0.0d0, 1.0d0, 0.0d0, 0.01d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.01d0, 1.0d0, 1.0d0, 1.0d0, 0.01d0, 1.0d0, 1.0d0, 1.0d0, 0.0d0 /) 
g = 0.0d0
  call dlasq4(1, 5, z, 0, 5, 0.5d0, 0.3d0, 0.3d0, &
              0.3d0, 0.4d0, 0.5d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
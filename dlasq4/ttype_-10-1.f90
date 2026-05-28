program test_tc26
  implicit none
  double precision, dimension(16) :: z
  double precision :: tau, g
  integer :: ttype
  z = (/ 1,0,1,0,1,0,1,0,3,0,0,0,1,0,0,0 /)
  g = 0.0d0
  call dlasq4(1, 4, z, 0, 6, 0.5d0, 0.3d0, 4.0d0, &
              0.5d0, 0.4d0, 4.0d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
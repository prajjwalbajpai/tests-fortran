program test_tc20
  implicit none
  double precision, dimension(16) :: z
  double precision :: tau, g
  integer :: ttype
  z = (/ 1.0d0 ,0.0d0 ,1.0d0 ,0.0d0 ,1.0d0 ,0.0d0 ,2.0d0 ,0.0d0 ,1.0d0 ,0.0d0 , 0.5d0, 0.0d0 ,1.0d0 ,0.0d0 ,0.0d0 ,0.0d0  /)
  g = 0.0d0; tau = 999.0d0; ttype = 999
  call dlasq4(1, 4, z, 0, 5, 0.2d0, 0.1d0, 0.5d0, &
              0.2d0, 0.1d0, 0.5d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
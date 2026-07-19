program test_tc17_18
  implicit none
  double precision, dimension(16) :: z
  double precision :: tau, g
  integer :: ttype
  z = (/ 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, &
        1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0, 1.0d0, 0.0d0 /)
  g = 0.8d0
  ttype = -18
  call dlasq4(1, 4, z, 0, 4, 0.5d0, 0.3d0, 0.1d0, &
              0.1d0, 0.2d0, 0.3d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program

program test_tc31
  implicit none
  double precision, dimension(24) :: z
  double precision :: tau, g
  integer :: ttype

  z = (/ 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, &
         1.0d0, 0.0d0, 1.0d-6, 0.0d0, 1.0d0, 0.0d0, 1.0d-6, 0.0d0, &
         2.0d0, 0.0d0, 1.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0 /)
  g = -6.0d0

  call dlasq4(1, 6, z, 0, 7, 0.5d0, 0.1d0, 0.2d0, &
              0.8d0, 0.1d0, 0.2d0, tau, ttype, g)

  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
program test_tc37
  implicit none
  double precision, dimension(17) :: z
  double precision :: tau, g
  integer :: ttype

  z = (/ 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, &
         0.0d0, 0.0d0, 0.0d0, 0.0d0, 0.0d0, 10.0d0, 0.0d0, 1.0d0, 0.0d0 /)
  g = 0.0d0

  call dlasq4(1, 4, z, 0, 4, 5.0d0, 5.0d0, 1.0d0, &
              2.0d0, 2.0d0, 1.0d0, tau, ttype, g)

  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
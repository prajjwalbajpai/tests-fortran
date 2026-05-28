program test_cases78_loop
  implicit none
  double precision, dimension(24) :: z
  double precision :: tau, g
  integer :: ttype

  z(1)  = 0.0d0
  z(2)  = 0.0d0
  z(3)  = 0.0d0
  z(4)  = 2.0d0
  z(5)  = 0.0d0
  z(6)  = 1.0d0
  z(7)  = 0.0d0
  z(8)  = 2.0d0
  z(9)  = 0.0d0
  z(10) = 1.0d0
  z(11) = 0.0d0
  z(12) = 2.0d0
  z(13) = 0.0d0
  z(14) = 1.0d0
  z(15) = 0.0d0
  z(16) = 2.0d0
  z(17) = 0.0d0
  z(18) = 1.0d0
  z(19) = 0.0d0
  z(20) = 0.0d0
  z(21) = 0.0d0
  z(22) = 0.0d0
  z(23) = 0.0d0
  z(24) = 0.0d0


  g = -6.0d0

  call dlasq4(1, 6, z, 0, 7, 0.5d0, 0.1d0, 0.2d0, &
              0.8d0, 0.1d0, 0.2d0, tau, ttype, g)

  print *, "tau   =", tau
  print *, "ttype =", ttype
  print *, "g     =", g
  ! Expected: ttype = -7

end program test_cases78_loop
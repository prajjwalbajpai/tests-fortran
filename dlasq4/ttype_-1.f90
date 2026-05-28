program test_tc1
  implicit none
  double precision, dimension(16) :: z
  double precision :: tau, g
  integer :: ttype
	z = (/ 5.0d0, 0.0d0, 7.0d0, 0.0d0, 9.0d0, 0.0d0, 3.0d0, 0.0d0, &
			10.0d0, 0.0d0, 4.5d0, 0.0d0, 18.0d0, 0.0d0, 0.0d0, 0.0d0 /)
  g = 0.0d0
  call dlasq4(1, 4, z, 0, 4, -0.5d0, 0.15d0, 0.1d0, &
              0.8d0, 0.7d0, 0.6d0, tau, ttype, g)
  print *, "tau=", tau, "ttype=", ttype, "g=", g
end program
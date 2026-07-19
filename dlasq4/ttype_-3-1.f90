program test_d4_ttype__3_1
  implicit none
  double precision, dimension(17) :: z
  double precision :: tau, g
  integer :: ttype, j

  z(1) = 0.0d0
  z(2) = 0.0d0
  z(3) = 0.0d0
  z(4) = 0.0d0
  z(5) = 0.0d0
  z(6) = 0.0d0
  z(7) = 1.00000000000000000d+00
  z(8) = 0.0d0
  z(9) = 4.00000000000000000d+00
  z(10) = 0.0d0
  z(11) = 1.00000000000000000d+00
  z(12) = 0.0d0
  z(13) = 1.00000000000000000d+00
  z(14) = 0.0d0
  z(15) = 0.0d0
  z(16) = 0.0d0
  z(17) = 0.0d0
  g = 0.0d0
  call dlasq4(1, 4, z, 0, 4, 3.00000000000000000d+00, 2.00000000000000000d+00, 4.00000000000000000d+00, &
               3.00000000000000000d+00, 2.00000000000000000d+00, 4.00000000000000000d+00, tau, ttype, g)
  do j = 1, 17
    write(*, '(ES25.17E3)', advance='no') z(j)
  end do
  print *
end program test_d4_ttype__3_1

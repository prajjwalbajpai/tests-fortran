program test_dlapy3
  implicit none
  double precision :: x, y, z, result

  ! External LAPACK function
  double precision :: dlapy3
  external :: dlapy3

  ! Assign very large values to x, y, z
  x = 1.0d-200
  y = 1.0d-200
  z = 1.0d-200

  ! Compute Euclidean norm
  result = dlapy3(x, y, z)

  ! Print the result
  print *, "Euclidean norm of (x, y, z): ", result
  ! Expected output: sqrt(3^2 + 4^2 + 12^2) = sqrt(169) = 13
end program test_dlapy3

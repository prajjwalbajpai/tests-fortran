program dlaqr1_example_n2
  implicit none
  integer, parameter :: n = 2
  integer :: ldh
  double precision :: H(n, n)
  double precision :: sr1, si1, sr2, si2
  double precision :: v(n)
  integer :: i, j

  ! Example 2x2 upper Hessenberg matrix
  H = reshape([ 1.0d0, 3.0d0, &
                2.0d0, 4.0d0 ], [n, n])

  ldh = n

  ! Example shifts (real and imaginary parts)
  sr1 = 1.5d0
  si1 = 1.0d0
  sr2 = 1.0d0
  si2 = 2.0d0

  ! Output vector
  v = 0.0d0

  ! Print H in row-major order
  print *, 'Matrix H (row-major order):'
  do i = 1, n
    write(*,'(2F10.4)') (H(i, j), j = 1, n)
  end do

  ! Call DLAQR1
  call dlaqr1(n, H, ldh, sr1, si1, sr2, si2, v)

  print *, 'Resulting vector v:'
  do i = 1, n
    print *, v(i)
  end do
end program dlaqr1_example_n2

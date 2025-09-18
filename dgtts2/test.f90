program test_dgtts2
  implicit none
  integer :: n, nrhs
  double precision :: dl(2), d(3), du(2), du2(1)
  integer :: ipiv(3)
  double precision :: b(3,3)
  integer :: i, j

  n = 3
  nrhs = 3

  ! LU factorization of some tridiagonal matrix (assumed known)
  dl   = [0.5d0, 0.5d0]                     ! L sub-diagonal multipliers
  d    = [2.0d0, 1.0d0, 0.5d0]              ! U diagonal
  du   = [1.0d0, 1.0d0]                     ! U super-diagonal
  du2  = [0.0d0]                            ! U second super-diagonal (not used for n=3)
  ipiv = [1, 3, 3]                          ! Pivot indices (from DGTTRF)

  ! Right-hand side matrix B (each column is a RHS)
  b = reshape([7.0d0, 2.0d0, 1.0d0, &
               8.0d0, 3.0d0, 1.5d0, &
               7.0d0, 4.0d0, 2.0d0], [3,3])

  ! Solve A * X = B
  call dgtts2(0, n, nrhs, dl, d, du, du2, ipiv, b, n)

  ! Output result
  print *, "Solution X:"
  do j = 1, nrhs
     print *, "RHS ", j, ":"
     do i = 1, n
        print *, b(i,j)
     end do
  end do

end program test_dgtts2

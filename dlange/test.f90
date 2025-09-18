program test_dlange
  implicit none

  ! Declare LAPACK external function
  double precision dlange
  external dlange

  integer :: m, n, lda, i, j
  double precision :: a(3,4), work(3)
  double precision :: norm1, normi, normf, maxnorm

  ! Matrix dimensions
  m = 3
  n = 4
  lda = 3

  ! Define a sample 3x4 matrix (column-major order)
  a = reshape([342.0d0,  2123.0d0,   323342.0d0, &
               8123.0d0, 523.0d0,    6344.0d0, &
               9909.0d0, 85464.0d0,  94123.0d0, &
               10.0d0,   112334.0d0, 124343.0d0], [3,4])

  ! Print the matrix
  print *, 'Matrix A (3x4):'
  do i = 1, m
     write(*, '(4F8.2)') (a(i,j), j = 1, n)
  end do

  ! Compute different norms
  norm1 = dlange('1', m, n, a, lda, work)   ! 1-norm (max column sum)
  normi = dlange('I', m, n, a, lda, work)   ! Infinity norm (max row sum)
  normf = dlange('F', m, n, a, lda, work)   ! Frobenius norm
  maxnorm = dlange('M', m, n, a, lda, work)

  ! Print the results
  print *
  print *, '1-norm         = ', norm1
  print *, 'Infinity norm  = ', normi
  print *, 'Frobenius norm = ', normf
  print *, 'max norm = ', maxnorm

end program test_dlange

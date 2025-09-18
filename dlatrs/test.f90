program test_dlatrs_2x2_no_scale
  implicit none

  character :: uplo, trans, diag, normin
  integer :: n, lda, info, i, j
  double precision :: A(2,2), x(2), scale, cnorm(2)

  external :: dlatrs

  ! Problem setup
  n     = 2
  lda   = 2
  uplo  = 'U'   ! Upper triangular
  trans = 'N'   ! No transpose
  diag  = 'N'   ! Non-unit diagonal
  normin = 'N'  ! Let DLATRS compute CNORM
  scale = 1.0d0 ! Initial scale

  ! Matrix A = [ 4  2
  !              0  3 ]
  A(1,1) = 4.0d0
  A(1,2) = 2.0d0
  A(2,1) = 0.0d0
  A(2,2) = 3.0d0

  ! Right-hand side vector b
  x(1) = 10.0d0
  x(2) = 9.0d0

  ! Clear CNORM
  cnorm = 0.0d0

  ! Call DLATRS to solve A*x = b
  call dlatrs(uplo, trans, diag, normin, n, A, lda, x, scale, cnorm, info)

  ! Output results
  print *, "Solution x:"
  do i = 1, n
     print "(ES20.10E3)", x(i)
  end do

   print *, "CNORM:"
  do i = 1, n
     print "(ES20.10E3)", cnorm(i)
  end do

  

  print *, "Scale factor (should be 1.0):", scale
  print *, "Info:", info
end program test_dlatrs_2x2_no_scale

program test_dlacn2_print_here
  implicit none

  integer, parameter :: N = 4, LDA = N
  integer :: i, j, kase, isave(3), isgn(N)
  double precision :: est, A(N,N), x(N), v(N), work(N)
  double precision, parameter :: one = 1.0d0, zero = 0.0d0

  external :: dlacn2, dgemv, dcopy

  ! Construct matrix to force the "jlast != abs(x(isave(2)))" condition
  ! Columns:    1     2     3     4
  A = reshape( [ 1.0d0, 10.0d0, -1.0d0,  0.0d0, &
                 1.0d0, 10.0d0, -1.0d0,  0.0d0, &
                 1.0d0,  0.0d0, 10.0d0,  0.0d0, &
                 7.0d0,  0.0d0,  2.0d0,  1.0d0 ], &
                 shape=[N,N] )

  print *, "Matrix A:"
  do i = 1, N
     print '(4F8.2)', (A(i,j), j=1,N)
  end do
  print *, " "

  kase = 0
  est = 0.0d0
  isave = 0

  do
     call dlacn2(N, v, x, isgn, est, kase, isave)

     if (kase == 0) exit

     if (kase == 1) then
        call dgemv('N', N, N, one, A, N, x, 1, zero, work, 1)
        call dcopy(N, work, 1, x, 1)
     else if (kase == 2) then
        call dgemv('T', N, N, one, A, N, x, 1, zero, work, 1)
        call dcopy(N, work, 1, x, 1)
     end if
  end do

  print *, "Estimated 1-norm: ", est
  print *, "Final vector V:"
  do i = 1, N
     print '(F10.2)', v(i)
  end do
  print *, "ISAVE: ", isave
end program test_dlacn2_print_here

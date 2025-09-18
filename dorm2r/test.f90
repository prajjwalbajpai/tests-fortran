program dorm2r_left_trans_example
  implicit none
  integer, parameter :: m = 3, n = 3, k = 3, lda = 3, ldc = 3, lwork = 3
  integer :: info, i, j
  double precision :: a(lda, k), c(ldc, n), tau(k), work(lwork)
  character :: side, trans

  external dorm2r

  ! Set: apply Q' (Q Transpose) from the left
  side = 'L'
  trans = 'T'

  ! Set distinct values for the reflector matrix A (3x3)
  ! Example: fill with an "increasing row" pattern
  a = 0.0d0
  a(1,1) = 10.0d0
  a(2,1) = 20.0d0
  a(2,2) = 30.0d0
  a(3,1) = 40.0d0
  a(3,2) = 50.0d0
  a(3,3) = 60.0d0
  a(1,2) = 200.0d0
  a(1,3) = 123.0d0
  a(2,3) = 200.0d0

  ! Tau vector (use distinct values)
  tau(1) = 2.0d0
  tau(2) = 3.0d0
  tau(3) = 4.0d0

  ! Set C to a pattern: use C(i,j) = 5*i + 2*j
  do i = 1, m
    do j = 1, n
      c(i, j) = 5.0d0 * i + 2.0d0 * j
    end do
  end do

  ! Initialize work vector
  work = 0.0d0

  ! Print input matrix A
  print *, "Input matrix A (row by row):"
  do i = 1, m
    do j = 1, k
      write(*,'(F30.2)', advance='no') a(i,j)
    end do
    write(*,*)
  end do

  ! Print tau
  print *, "Tau vector:"
  do i = 1, k
    write(*,'(F30.2)', advance='no') tau(i)
  end do
  write(*,*)

  ! Print input matrix C
  print *, "Input matrix C (row by row):"
  do i = 1, m
    do j = 1, n
      write(*,'(F40.10)', advance='no') c(i,j)
    end do
    write(*,*)
  end do

  ! Print work before call
  print *, "Work vector before dorm2r:"
  do i = 1, lwork
    write(*,'(F40.10)', advance='no') work(i)
  end do
  write(*,*)

  ! Apply Q' from left to C
  call dorm2r(side, trans, m, n, k, a, lda, tau, c, ldc, work, info)
  print *, "Info after dorm2r:", info

  ! Print output matrix C
  print *, "Output matrix C (after applying Q^T from left; row by row):"
  do i = 1, m
    do j = 1, n
      write(*,'(F30.10)', advance='no') c(i, j)
    end do
    write(*,*)
  end do

end program dorm2r_left_trans_example

program test_dorml2_right_transpose
  implicit none

  external dorml2

  integer, parameter :: m = 3, n = 2, k = 1, lda = 1, ldc = 3
  double precision :: a(lda, n), tau(k), c(ldc, n), work(m)
  integer :: info
  integer :: i, j

  a = 0.0d0
  tau = 0.0d0
  c = 0.0d0
  work = 0.0d0

  ! Reflector: v = [1, 0], tau = 2
  a(1,1) = 1.0d0
  a(1,2) = 0.0d0
  tau(1) = 2.0d0

  ! C =
  ! [1 4]
  ! [2 5]
  ! [3 6]
  c(1,1) = 1.0d0
  c(2,1) = 2.0d0
  c(3,1) = 3.0d0
  c(1,2) = 4.0d0
  c(2,2) = 5.0d0
  c(3,2) = 6.0d0

  print *, 'RIGHT TRANSPOSE CASE: Input C'
  do i = 1, m
    write(*,'(2(f10.4,1x))') ( c(i,j), j = 1, n )
  end do

  call dorml2('R', 'T', m, n, k, a, lda, tau, c, ldc, work, info)

  print *, 'INFO = ', info
  print *, 'Output C'
  do i = 1, m
    write(*,'(2(f10.4,1x))') ( c(i,j), j = 1, n )
  end do

  print *, 'WORK array:'
  write(*,'(3(f10.4,1x))') ( work(i), i = 1, m )

end program test_dorml2_right_transpose
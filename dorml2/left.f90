program test_dorml2_left
  implicit none

  external dorml2

  integer, parameter :: m = 2, n = 3, k = 1, lda = 1, ldc = 2
  double precision :: a(lda, m), tau(k), c(ldc, n), work(n)
  integer :: info
  integer :: i, j

  a = 0.0d0
  tau = 0.0d0
  c = 0.0d0

  ! Reflector: v = [1, 0], tau = 2 → flips first row
  a(1,1) = 1.0d0
  a(1,2) = 0.0d0
  tau(1) = 2.0d0

  ! C =
  ! [1 3 5
  !  2 4 6]
  c(1,1) = 1.0d0
  c(2,1) = 2.0d0
  c(1,2) = 3.0d0
  c(2,2) = 4.0d0
  c(1,3) = 5.0d0
  c(2,3) = 6.0d0

  print *, 'LEFT CASE: Input C'
  do i = 1, m
    write(*,'(3(f10.4,1x))') ( c(i,j), j = 1, n )
  end do

  call dorml2('L', 'N', m, n, k, a, lda, tau, c, ldc, work, info)

  print *, 'INFO = ', info
  print *, 'Output C'
  do i = 1, m
    write(*,'(3(f10.4,1x))') ( c(i,j), j = 1, n )
  end do

  print *, 'WORK array:'
  write(*,'(3(f10.4,1x))') ( work(j), j = 1, n )

end program test_dorml2_left
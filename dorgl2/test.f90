program test_dorgl2
  implicit none

  integer, parameter :: m = 3
  integer, parameter :: n = 4
  integer, parameter :: k = 2
  integer, parameter :: lda = m

  double precision :: A(lda, n)
  double precision :: TAU(k)
  double precision :: WORK(m)
  integer :: INFO
  integer :: i, j

  external dorgl2

  ! Preset input matrix.
  ! This is a deterministic test matrix, not random.
  ! The first K rows should contain reflector data.
  A(1,1) = 1.0d0
  A(1,2) = 0.2d0
  A(1,3) = -0.4d0
  A(1,4) = 0.6d0

  A(2,1) = 0.0d0
  A(2,2) = 1.0d0
  A(2,3) = -0.3d0
  A(2,4) = 0.8d0

  A(3,1) = 0.0d0
  A(3,2) = 0.0d0
  A(3,3) = 0.0d0
  A(3,4) = 0.0d0

  ! Preset tau values
  TAU(1) = 0.75d0
  TAU(2) = 0.50d0

  ! Call LAPACK routine
  call dorgl2(m, n, k, A, lda, TAU, WORK, INFO)

  print '(I0)', INFO

  do i = 1, m
    print '(4(ES24.16,1X))', A(i,1), A(i,2), A(i,3), A(i,4)
  end do

  do i = 1, m
    print '(ES24.16)', WORK(i)
  end do

end program test_dorgl2
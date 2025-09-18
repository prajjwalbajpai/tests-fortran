program test_dlarfg_safmin_branch_largeN
  implicit none
  integer :: n
  double precision :: alpha, tau, safmin
  double precision, allocatable :: x(:)
  external :: dlarfg
  double precision :: dlamch

  ! Get machine safe minimum
  safmin = dlamch('S')

  ! Set problem size
  n = 4

  ! Set ALPHA and X to values much smaller than SAFMIN to trigger scaling
  alpha = safmin * 1.0d-5
  allocate(x(n - 1))
  x = safmin * 1.0d-5  ! Fill entire x with subnormal values

  print *, "Input:"
  print *, "safmin =", safmin
  print *, "alpha =", alpha
  print *, "x =", x

  ! Call DLARFG to compute the Householder reflector
  call dlarfg(n, alpha, x, 1, tau)

  print *, "After DLARFG (safmin-scaling expected):"
  print *, "alpha (beta) =", alpha
  print *, "x (v) =", x
  print *, "tau =", tau

  deallocate(x)
end program test_dlarfg_safmin_branch_largeN

program test_dlacn2_specific_values
  implicit none

  ! Parameters
  integer, parameter :: N = 4 ! The size of the vectors

  ! Local variables for DLACN2
  double precision :: v(N)
  double precision :: x(N)
  integer          :: isgn(N)
  double precision :: est
  integer          :: kase
  integer          :: isave(3)

  ! External LAPACK routine
  external :: dlacn2

  ! --- Setup for a single, artificial call ---
  ! We are providing specific, non-zero vectors for X and V.
  ! To make DLACN2 use our X vector, we set KASE=1, simulating
  ! a call in the middle of a reverse-communication loop.

  x = (/ 1.0d0, 2.0d0, 3.0d0, 4.0d0 /)
  v = (/ 5.0d0, 3.0d0, 1.0d0, 5.0d0 /)

  ! Initialize other parameters for the call
  isgn = (/ 1, 1, 1, 1 /) ! Arbitrary signs
  est = 10.0d0             ! A pretend current estimate
  kase = 1                 ! CRITICAL: Set to 1 to use the input X
  isave = (/ 2, 3, 1 /)      ! Arbitrary saved state


  print *, "--- Showing a single DLACN2 call with user-specified vectors ---"
  print *, "NOTE: KASE is set to 1 to simulate a mid-process call."
  print *, " "

  print *, "Values BEFORE the call:"
  print *, "  Vector X:  ", x
  print *, "  Vector V:  ", v
  print *, "  Estimate (EST): ", est
  print *, "  Flag (KASE):    ", kase
  print *, " "

  ! --- The single function call to DLACN2 ---
  call dlacn2(N, v, x, isgn, est, kase, isave)

  print *, "--- Values AFTER the call ---"
  print *, "DLACN2 has updated the values based on the inputs."
  print *, " "
  print *, "  New Vector X:   ", x
  print *, "  New Vector V:   ", v
  print *, "  Updated EST:    ", est
  print *, "  New KASE:       ", kase ! Will be 0, 1, or 2

end program test_dlacn2_specific_values

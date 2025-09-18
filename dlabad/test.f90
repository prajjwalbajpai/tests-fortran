program test_dlabad
  implicit none

  double precision :: small, large
  double precision :: dlamch
  external dlabad

  ! Correct usage of DLAMCH function
  small = 10.0d200
  large = 10.0d2001

  print *, 'original small: ', small
  print *, 'original large: ', large

  ! Call DLABAD to possibly adjust SMALL and LARGE
  call dlabad(small, large)

  print *, 'Adjusted small:', small
  print *, 'Adjusted large:', large
end program test_dlabad

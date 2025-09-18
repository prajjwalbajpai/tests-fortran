program test_dlartg_large
  implicit none
  double precision :: f, g, c, s, r

  ! Assign large values to f and g to trigger scaling
  f = 1.0d+200
  g = 1.0d+200

  ! Call the LAPACK routine DLARTG
  call dlartg(f, g, c, s, r)

  ! Output the results
  print *, 'Input F:', f
  print *, 'Input G:', g
  print *, 'Cosine (C):', c
  print *, 'Sine (S):', s
  print *, 'Resultant R:', r
  print *, 'Check: C^2 + S^2 =', c**2 + s**2
end program test_dlartg_large

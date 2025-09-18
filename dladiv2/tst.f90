PROGRAM ComplexDivisionExample
  IMPLICIT NONE

  ! Declare variables for the complex numbers (real parts only)
  DOUBLE PRECISION :: A, B, C, D  ! Inputs: A+iB / C+iD
  DOUBLE PRECISION :: R, T        ! Precomputed ratio and scaling

  ! External function declaration (since DLADIV2 is from LAPACK)
  DOUBLE PRECISION :: DLADIV2
  EXTERNAL DLADIV2

  ! Example values: Let's divide (3 + 4i) by (1 + 2i)
  A = 3.0D0
  B = 0.0D0
  C = 1.0D0
  D = 2.0D0
  R = 21.0
  T = 5.0

  PRINT *, 'Answer: ', DLADIV2(A, B, C, D, R, T)

END PROGRAM ComplexDivisionExample

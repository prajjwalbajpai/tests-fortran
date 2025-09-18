! =====================================================================
! Main Program: test_dlarf1f_lastv_gt_1 (Triggers lastv>1 for SIDE='L')
! =====================================================================
PROGRAM test_dlarf1f_lastv_gt_1
  IMPLICIT NONE

  INTEGER, PARAMETER :: M = 2, N = 2, LDC = M, INCV = 1
  REAL(8), DIMENSION(LDC, N) :: C
  REAL(8), DIMENSION(M) :: V
  REAL(8), DIMENSION(N) :: WORK
  REAL(8) :: TAU
  INTEGER :: I, J

  ! --- Initialization ---
  DO J = 1, N
    DO I = 1, M
      C(I, J) = (J - 1) * M + I
    END DO
  END DO
  ! At least the first two elements of V are nonzero
  V = [0.5,0.5]
  TAU = 1.0d0

  ! --- Execution & Output ---
  WRITE(*, '(A)') 'Original matrix C:'
  DO I = 1, M
    WRITE(*, '(3F8.3)') (C(I, J), J = 1, N)
  END DO

  CALL dlarf1f('L', M, N, V, INCV, TAU, C, LDC, WORK)

  WRITE(*, *)
  WRITE(*, '(A)') 'Matrix C after applying the reflector (lastv>1 branch):'
  DO I = 1, M
    WRITE(*, '(3F8.3)') (C(I, J), J = 1, N)
  END DO

CONTAINS

SUBROUTINE dlarf1f( SIDE, M, N, V, INCV, TAU, C, LDC, WORK )
  IMPLICIT NONE
  CHARACTER, INTENT(IN) :: SIDE
  INTEGER, INTENT(IN) :: INCV, LDC, M, N
  DOUBLE PRECISION, INTENT(IN) :: TAU
  DOUBLE PRECISION, INTENT(IN) :: V( * )
  DOUBLE PRECISION, INTENT(INOUT) :: C( LDC, * )
  DOUBLE PRECISION, INTENT(OUT) :: WORK( * )

  DOUBLE PRECISION, PARAMETER :: ONE = 1.0D+0, ZERO = 0.0D+0
  LOGICAL :: APPLYLEFT
  INTEGER :: I, LASTV, LASTC

  LOGICAL, EXTERNAL :: lsame
  EXTERNAL dgemv, dger, daxpy, dscal

  applyleft = lsame( side, 'L' )
  lastv = 1; lastc = 0
  IF( tau.NE.zero ) THEN
     IF( applyleft ) THEN; lastv = m; ELSE; lastv = n; END IF
     IF( incv.GT.0 ) THEN; i = 1 + (lastv-1) * incv; ELSE; i = 1; END IF
     DO WHILE( lastv.GT.1 .AND. v( i ).EQ.zero ); lastv = lastv - 1; i = i - incv; END DO
     IF( applyleft ) THEN; lastc = iladlc(lastv, n, c, ldc); ELSE; lastc = iladlr(m, lastv, c, ldc); END IF
  END IF
  IF( lastc.EQ.0 ) RETURN
  IF( applyleft ) THEN
     IF( lastv.EQ.1 ) THEN
        CALL dscal(lastc, one - tau, c, ldc)
     ELSE
        CALL dgemv( 'Transpose', lastv-1, lastc, one, c(2,1), ldc, v(1+incv), incv, zero, work, 1)
        CALL daxpy(lastc, one, c, ldc, work, 1)
        CALL daxpy(lastc, -tau, work, 1, c, ldc)
        CALL dger(lastv-1, lastc, -tau, v(1+incv), incv, work, 1, c(2,1), ldc)
     END IF
  ELSE
     IF( lastv.EQ.1 ) THEN
        CALL dscal(lastc, one - tau, c, 1)
     ELSE
        CALL dgemv( 'No transpose', lastc, lastv-1, one, c(1,2), ldc, v(1+incv), incv, zero, work, 1 )
        CALL daxpy(lastc, one, c(1,1), 1, work, 1)
        CALL daxpy(lastc, -tau, work, 1, c(1,1), 1)
        CALL dger( lastc, lastv-1, -tau, work, 1, v(1+incv), incv, c(1,2), ldc )
     END IF
  END IF
END SUBROUTINE dlarf1f

INTEGER FUNCTION iladlr( M, N, A, LDA )
  IMPLICIT NONE
  INTEGER, INTENT(IN) :: M, N, LDA
  DOUBLE PRECISION, INTENT(IN) :: A( LDA, * )
  INTEGER :: J
  IF( M.EQ.0 .OR. N.EQ.0 ) THEN
     iladlr = 0
  ELSE
     iladlr = M
     DO WHILE( iladlr.GE.1 )
        DO J = 1, N
           IF( A( iladlr, J ).NE.0.0D0 ) RETURN
        END DO
        iladlr = iladlr - 1
     END DO
  END IF
END FUNCTION iladlr

INTEGER FUNCTION iladlc( M, N, A, LDA )
  IMPLICIT NONE
  INTEGER, INTENT(IN) :: M, N, LDA
  DOUBLE PRECISION, INTENT(IN) :: A( LDA, * )
  INTEGER :: I
  IF( M.EQ.0 .OR. N.EQ.0 ) THEN
     iladlc = 0
  ELSE
     iladlc = N
     DO WHILE( iladlc.GE.1 )
        DO I = 1, M
           IF( A( I, iladlc ).NE.0.0D0 ) RETURN
        END DO
        iladlc = iladlc - 1
     END DO
  END IF
END FUNCTION iladlc

! Dummy external routines (replace with BLAS if linking with LAPACK/BLAS)
SUBROUTINE dscal(N, DA, DX, INCX)
  INTEGER, INTENT(IN) :: N, INCX
  DOUBLE PRECISION, INTENT(IN) :: DA
  DOUBLE PRECISION, INTENT(INOUT) :: DX(*)
  INTEGER :: I, IX
  IF (N <= 0) RETURN
  IF (INCX == 1) THEN
    DO I = 1, N
      DX(I) = DA * DX(I)
    END DO
  ELSE
    IX = 1
    DO I = 1, N
      DX(IX) = DA * DX(IX)
      IX = IX + INCX
    END DO
  END IF
END SUBROUTINE dscal

! Minimal lsame for demonstration
LOGICAL FUNCTION lsame(CA, CB)
  CHARACTER, INTENT(IN) :: CA, CB
  lsame = (CA == CB)
END FUNCTION lsame

END PROGRAM test_dlarf1f_lastv_gt_1

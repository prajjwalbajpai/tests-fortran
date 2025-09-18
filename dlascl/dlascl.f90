PROGRAM dlascl_lower_symmetric_band_example
    IMPLICIT NONE

    ! Declare the external LAPACK subroutine
    INTERFACE
        SUBROUTINE DLASCL(TYPE, KL, KU, CFROM, CTO, M, N, A, LDA, INFO)
            CHARACTER*1 :: TYPE
            INTEGER :: KL, KU, M, N, LDA, INFO
            DOUBLE PRECISION :: CFROM, CTO
            DOUBLE PRECISION :: A(LDA,*)
        END SUBROUTINE DLASCL
    END INTERFACE

    ! Matrix parameters
    INTEGER, PARAMETER :: N = 5, KL = 2
    INTEGER, PARAMETER :: LDA = KL + 1

    ! Array to hold the lower symmetric band matrix in LAPACK format
    DOUBLE PRECISION :: A(LDA, N)
    DOUBLE PRECISION :: CFROM, CTO
    INTEGER :: INFO

    ! --- Program Start ---
    WRITE(*,*) '--- Example of DLASCL with Lower Symmetric Band Matrix (TYPE=''B'') ---'
    WRITE(*,'(A,I2,A,I2,A)') 'Matrix is ', N, 'x', N, '.'
    WRITE(*,'(A,I2,A)') 'Lower bandwidth KL=', KL, '.'
    WRITE(*,'(A,I2,A,I2,A)') 'Storage Array A is ', LDA, 'x', N, '.'
    WRITE(*,*)

    ! Initialize the storage array to zero
    A = 0.0D0

    ! --- Populate the lower symmetric band matrix ---
    ! For lower band, element A_full(i,j) is stored at A(1 + i - j, j) for i >= j and i - j <= KL

    ! Main diagonal
    A(1,1) = 1.1D0
    A(1,2) = 2.2D0
    A(1,3) = 3.3D0
    A(1,4) = 4.4D0
    A(1,5) = 5.5D0

    ! First sub-diagonal
    A(2,2) = 6.1D0
    A(2,3) = 7.2D0
    A(2,4) = 8.3D0
    A(2,5) = 9.4D0

    ! Second sub-diagonal
    A(3,3) = 10.1D0
    A(3,4) = 11.2D0
    A(3,5) = 12.3D0

    ! Print the raw storage array before scaling
    WRITE(*,'(A)') "Raw Storage Array 'A' (3x5) Before Scaling:"
    CALL print_raw_storage_array(A, LDA, N)
    WRITE(*,*)

    ! Define scaling factors
    CFROM = 1.0D0
    CTO   = 10.0D0

    ! Call DLASCL to perform the scaling
    CALL DLASCL('B', KL, KL, CFROM, CTO, N, N, A, LDA, INFO)

    ! Check for errors
    IF (INFO .NE. 0) THEN
        WRITE(*,*) 'DLASCL returned an error, INFO = ', INFO
    ELSE
        WRITE(*,'(A,F6.1,A,F6.1,A,F6.1,A)') 'Matrix after scaling by ', &
            CTO, '/', CFROM, ' = ', CTO/CFROM, ':'
        WRITE(*,*)

        ! Print the raw storage array after scaling
        WRITE(*,'(A)') "Raw Storage Array 'A' (3x5) After Scaling:"
        CALL print_raw_storage_array(A, LDA, N)
        WRITE(*,*)
    END IF

CONTAINS

    ! Helper subroutine to print the raw storage array A(LDA, N)
    SUBROUTINE print_raw_storage_array(storage_array, num_rows, num_cols)
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: num_rows, num_cols
        DOUBLE PRECISION, INTENT(IN) :: storage_array(num_rows, num_cols)
        INTEGER :: i, j

        WRITE(*,'(5X, A)', ADVANCE='NO') ' '
        DO j = 1, num_cols
            WRITE(*,'(A,I1,A)', ADVANCE='NO') '  Col ', j, ' '
        END DO
        WRITE(*,*)
        WRITE(*,'(A)') '-------------------------------------------'

        DO i = 1, num_rows
            WRITE(*,'(A,I1,A)', ADVANCE='NO') 'Row ', i, ': '
            DO j = 1, num_cols
                WRITE(*,'(F8.2)', ADVANCE='NO') storage_array(i, j)
            END DO
            WRITE(*,*) ! Newline after each row
        END DO
    END SUBROUTINE print_raw_storage_array

    ! Helper subroutine to print a symmetric band matrix in full logical form
    SUBROUTINE print_symmetric_band_matrix(AB, LDAB, N, KL)
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: LDAB, N, KL
        DOUBLE PRECISION, INTENT(IN) :: AB(LDAB, N)
        INTEGER :: i, j
        DOUBLE PRECISION :: val

        DO i = 1, N
            DO j = 1, N
                IF (i >= j .AND. i - j <= KL) THEN
                    val = AB(1 + i - j, j)
                    WRITE(*,'(F8.2)', ADVANCE='NO') val
                ELSE IF (j > i .AND. j - i <= KL) THEN
                    val = AB(1 + j - i, i)
                    WRITE(*,'(F8.2)', ADVANCE='NO') val
                ELSE
                    WRITE(*,'(F8.2)', ADVANCE='NO') 0.0D0
                END IF
            END DO
            WRITE(*,*)
        END DO
    END SUBROUTINE print_symmetric_band_matrix

END PROGRAM dlascl_lower_symmetric_band_example

!---------------------------------------------------------------
! The correct logical view of the matrix (before scaling) is:
!
!     1.10   6.10  10.10   0.00   0.00
!     6.10   2.20   7.20  11.20   0.00
!    10.10   7.20   3.30   8.30  12.30
!     0.00  11.20   8.30   4.40   9.40
!     0.00   0.00  12.30   9.40   5.50
!
! After scaling by 10, multiply all nonzero entries by 10.
!---------------------------------------------------------------

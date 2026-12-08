!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetColumn with a column index (csrMat_GetColumn1, 1b)
!
! Description:
!   A dense 3 x 4 matrix with entries A(i, j) = 10 i + j is stored as
!   a CSR matrix. One column is extracted with GetColumn. Then the
!   column is scaled and added to an existing vector
!   (addContribution). Several columns are summed and added to a
!   vector by passing an array of column indices.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetColumn
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nrow = 3, ncol = 4
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(nrow, ncol)
INTEGER(I4B) :: ii, jj

DO jj = 1, ncol
  DO ii = 1, nrow
    Ad(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO
CALL InitiateCSR(mat, Ad)

! Test 1: one column (csrMat_GetColumn1)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = -1.0_DFP
  CALL GetColumn(obj=mat, iColumn=3, VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE - Ad(:, 3)) .LT. tol), "GetColumn1: column 3")
END BLOCK

! Test 2: a column with no stored entry in a row gives zero
BLOCK
  TYPE(CSRMatrix_) :: diag
  REAL(DFP) :: VALUE(nrow), Ad2(nrow, nrow)
  Ad2 = 0.0_DFP
  DO ii = 1, nrow
    Ad2(ii, ii) = REAL(ii, DFP)
  END DO
  CALL InitiateCSR(diag, Ad2)
  VALUE = -1.0_DFP
  CALL GetColumn(obj=diag, iColumn=2, VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE - [0.0_DFP, 2.0_DFP, 0.0_DFP]) .LT. tol), &
          "GetColumn1: zeros outside the pattern")
  CALL DEALLOCATE(diag)
END BLOCK

! Test 3: scaled column added to VALUE (csrMat_GetColumn1)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 1.0_DFP
  CALL GetColumn(obj=mat, iColumn=2, VALUE=VALUE, scale=2.0_DFP, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - (1.0_DFP + 2.0_DFP * Ad(:, 2))) .LT. tol), &
          "GetColumn1: VALUE + scale * column 2")
END BLOCK

! Test 4: one column in an array (csrMat_GetColumn1b)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = -1.0_DFP
  CALL GetColumn(obj=mat, iColumn=[4], VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE - Ad(:, 4)) .LT. tol), "GetColumn1b: column 4")
END BLOCK

! Test 5: several columns summed and added (csrMat_GetColumn1b)
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 0.0_DFP
  CALL GetColumn(obj=mat, iColumn=[1, 3], VALUE=VALUE, scale=0.5_DFP, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - 0.5_DFP * (Ad(:, 1) + Ad(:, 3))) .LT. tol), &
          "GetColumn1b: 0.5 * (column 1 + column 3)")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(mat, Ad)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  REAL(DFP), INTENT(IN) :: Ad(:, :)

  REAL(DFP) :: A(SIZE(Ad))
  INTEGER(I4B) :: IA(SIZE(Ad, 1) + 1), JA(SIZE(Ad)), ii, jj, nnz

  nnz = 0
  IA(1) = 1
  DO ii = 1, SIZE(Ad, 1)
    DO jj = 1, SIZE(Ad, 2)
      IF (Ad(ii, jj) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = Ad(ii, jj)
        JA(nnz) = jj
      END IF
    END DO
    IA(ii + 1) = nnz + 1
  END DO
  CALL Initiate(obj=mat, A=A(1:nnz), IA=IA, JA=JA(1:nnz), &
                ncol=SIZE(Ad, 2))
END SUBROUTINE InitiateCSR

END PROGRAM main

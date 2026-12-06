!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetColumn with several columns gives their sum, with and
! without addContribution (csrMat_GetColumn1b)
!
! Description:
!   Regression test for issue #687. A dense 3 x 4 matrix with entries
!   A(i, j) = 10 i + j is stored as a CSR matrix. Without
!   addContribution, VALUE is overwritten with the sum of the listed
!   columns. With addContribution, this sum is added to VALUE.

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
REAL(DFP) :: A(nrow * ncol)
INTEGER(I4B) :: IA(nrow + 1), JA(nrow * ncol), ii, jj, nnz

nnz = 0
IA(1) = 1
DO ii = 1, nrow
  DO jj = 1, ncol
    nnz = nnz + 1
    A(nnz) = REAL(10 * ii + jj, DFP)
    JA(nnz) = jj
  END DO
  IA(ii + 1) = nnz + 1
END DO
CALL Initiate(obj=mat, A=A, IA=IA, JA=JA, ncol=ncol)

! Test 1: without addContribution, VALUE is column 1 + column 3
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = -1.0_DFP
  CALL GetColumn(obj=mat, iColumn=[1, 3], VALUE=VALUE)
  CALL OK(ALL(ABS(VALUE - [24.0_DFP, 44.0_DFP, 64.0_DFP]) .LT. tol), &
          "GetColumn1b: column 1 + column 3")
END BLOCK

! Test 2: with addContribution, the same sum is added to VALUE
BLOCK
  REAL(DFP) :: VALUE(nrow)
  VALUE = 1.0_DFP
  CALL GetColumn(obj=mat, iColumn=[1, 3], VALUE=VALUE, &
                 addContribution=.TRUE._LGT)
  CALL OK(ALL(ABS(VALUE - [25.0_DFP, 45.0_DFP, 65.0_DFP]) .LT. tol), &
          "GetColumn1b: VALUE + column 1 + column 3")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

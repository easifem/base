!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetRow with one row index (obj_GetRow1)
!
! Description:
!   A 4x4 sparse matrix is built from A, IA and JA. GetRow copies one
!   row into a dense vector. The entries outside the sparsity pattern
!   are zero. With addContribution, scale times the row is added to
!   the vector.
!
!   The matrix is
!
!   | 1 2 0 0 |
!   | 3 4 5 0 |
!   | 0 0 6 7 |
!   | 0 8 0 9 |

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetRow
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: VALUE(n)

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, &
                 6.0_DFP, 7.0_DFP, 8.0_DFP, 9.0_DFP], &
              IA=[1, 3, 6, 8, 10], &
              JA=[1, 2, 1, 2, 3, 3, 4, 2, 4])

! Test 1: row 2 is copied, the old entries of value are cleared
BLOCK
  VALUE = -1.0_DFP
  CALL GetRow(obj=mat, irow=2, VALUE=VALUE)
  CALL OK(Same(VALUE, [3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP]), &
          "GetRow1: row 2")
END BLOCK

! Test 2: the first and the last row
BLOCK
  CALL GetRow(obj=mat, irow=1, VALUE=VALUE)
  CALL OK(Same(VALUE, [1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "GetRow1: row 1")
  CALL GetRow(obj=mat, irow=4, VALUE=VALUE)
  CALL OK(Same(VALUE, [0.0_DFP, 8.0_DFP, 0.0_DFP, 9.0_DFP]), &
          "GetRow1: row 4")
END BLOCK

! Test 3: addContribution, value = value + scale * row
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=2, VALUE=VALUE, scale=2.0_DFP, &
              addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, [7.0_DFP, 9.0_DFP, 11.0_DFP, 1.0_DFP]), &
          "GetRow1: addContribution with scale")
END BLOCK

! Test 4: addContribution without scale uses scale = 1
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=3, VALUE=VALUE, &
              addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, [1.0_DFP, 1.0_DFP, 7.0_DFP, 8.0_DFP]), &
          "GetRow1: addContribution without scale")
END BLOCK

! Test 5: addContribution = .FALSE. copies the row, as when it is absent
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=2, VALUE=VALUE, &
              addContribution=.FALSE._LGT)
  CALL OK(Same(VALUE, [3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP]), &
          "GetRow1: addContribution = .FALSE.")
END BLOCK

! Test 6: value longer than the number of columns
BLOCK
  REAL(DFP) :: longValue(n + 2)
  longValue = -1.0_DFP
  CALL GetRow(obj=mat, irow=4, VALUE=longValue)
  CALL OK(Same(longValue, [0.0_DFP, 8.0_DFP, 0.0_DFP, 9.0_DFP, &
                           0.0_DFP, 0.0_DFP]), &
          "GetRow1: value longer than ncol")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! True if a and b agree entry by entry
FUNCTION Same(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LT. tol
END FUNCTION Same

END PROGRAM main

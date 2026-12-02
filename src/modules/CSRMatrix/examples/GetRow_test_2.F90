!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetRow with several row indices (obj_GetRow1b)
!
! Description:
!   A 4x4 sparse matrix is built from A, IA and JA. GetRow with a vector
!   of row indices writes all these rows into one dense vector. With
!   addContribution, scale times the sum of the rows is added to the
!   vector. Without it, the rows are copied one after another, so use
!   rows whose columns do not overlap.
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

! Test 1: rows 1 and 3 have no common column, both are copied
BLOCK
  VALUE = -1.0_DFP
  CALL GetRow(obj=mat, irow=[1, 3], VALUE=VALUE)
  CALL OK(Same(VALUE, [1.0_DFP, 2.0_DFP, 6.0_DFP, 7.0_DFP]), &
          "GetRow1b: rows 1 and 3")
END BLOCK

! Test 2: addContribution adds the sum of rows 1 and 2
BLOCK
  VALUE = 0.0_DFP
  CALL GetRow(obj=mat, irow=[1, 2], VALUE=VALUE, &
              addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, [4.0_DFP, 6.0_DFP, 5.0_DFP, 0.0_DFP]), &
          "GetRow1b: addContribution, sum of rows 1 and 2")
END BLOCK

! Test 3: addContribution with scale, value = value + scale * sum
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=[2, 4], VALUE=VALUE, scale=-1.0_DFP, &
              addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, [-2.0_DFP, -11.0_DFP, -4.0_DFP, -8.0_DFP]), &
          "GetRow1b: addContribution with scale")
END BLOCK

! Test 4: one row index gives the same result as GetRow1
BLOCK
  REAL(DFP) :: value1(n)
  CALL GetRow(obj=mat, irow=[3], VALUE=VALUE)
  CALL GetRow(obj=mat, irow=3, VALUE=value1)
  CALL OK(Same(VALUE, value1), "GetRow1b: one row index")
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

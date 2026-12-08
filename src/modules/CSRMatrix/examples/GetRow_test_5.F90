!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetRow with several rows sums them without addContribution
!
! Description:
!   Regression test for issue #734. Without addContribution, GetRow
!   with a list of rows (obj_GetRow1b) used to copy the rows one after
!   another, so a later row overwrote an earlier one at a shared
!   column. Now it returns the sum of the rows, as with
!   addContribution.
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
REAL(DFP) :: VALUE(n), value2(n)

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, &
                 6.0_DFP, 7.0_DFP, 8.0_DFP, 9.0_DFP], &
              IA=[1, 3, 6, 8, 10], &
              JA=[1, 2, 1, 2, 3, 3, 4, 2, 4])

! Test 1: rows 1 and 2 share columns 1 and 2; VALUE is their sum
BLOCK
  VALUE = -1.0_DFP
  CALL GetRow(obj=mat, irow=[1, 2], VALUE=VALUE)
  CALL OK(MAXVAL(ABS(VALUE - [4.0_DFP, 6.0_DFP, 5.0_DFP, 0.0_DFP])) &
          .LT. tol, "GetRow1b: sum of rows 1 and 2")
END BLOCK

! Test 2: the order of the rows does not change the result
BLOCK
  CALL GetRow(obj=mat, irow=[4, 2], VALUE=VALUE)
  CALL GetRow(obj=mat, irow=[2, 4], VALUE=value2)
  CALL OK(MAXVAL(ABS(VALUE - value2)) .LT. tol, &
          "GetRow1b: order of rows does not matter")
  CALL OK(MAXVAL(ABS(VALUE - [3.0_DFP, 12.0_DFP, 5.0_DFP, 9.0_DFP])) &
          .LT. tol, "GetRow1b: sum of rows 2 and 4")
END BLOCK

! Test 3: overwrite mode equals addContribution on a zero vector
BLOCK
  CALL GetRow(obj=mat, irow=[1, 2, 3, 4], VALUE=VALUE)
  value2 = 0.0_DFP
  CALL GetRow(obj=mat, irow=[1, 2, 3, 4], VALUE=value2, &
              addContribution=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(VALUE - value2)) .LT. tol, &
          "GetRow1b: both modes agree")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

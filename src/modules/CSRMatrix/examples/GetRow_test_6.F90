!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: GetRow with addContribution = .FALSE. overwrites VALUE
!
! Description:
!   Regression test for issue #733. obj_GetRow1 and obj_GetRow1b used
!   to test only whether addContribution is present. So
!   addContribution = .FALSE. added the row to VALUE. Now .FALSE.
!   works as an absent argument: VALUE is overwritten.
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

! Test 1: one row, addContribution = .FALSE. (obj_GetRow1)
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=2, VALUE=VALUE, scale=5.0_DFP, &
              addContribution=.FALSE._LGT)
  CALL OK(MAXVAL(ABS(VALUE - [3.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP])) &
          .LT. tol, "GetRow1: addContribution = .FALSE.")
END BLOCK

! Test 2: two rows, addContribution = .FALSE. (obj_GetRow1b)
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=[1, 2], VALUE=VALUE, &
              addContribution=.FALSE._LGT)
  CALL OK(MAXVAL(ABS(VALUE - [4.0_DFP, 6.0_DFP, 5.0_DFP, 0.0_DFP])) &
          .LT. tol, "GetRow1b: addContribution = .FALSE.")
END BLOCK

! Test 3: addContribution = .TRUE. still adds scale * sum of rows
BLOCK
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, irow=[1, 2], VALUE=VALUE, scale=2.0_DFP, &
              addContribution=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(VALUE - [9.0_DFP, 13.0_DFP, 11.0_DFP, 1.0_DFP])) &
          .LT. tol, "GetRow1b: addContribution = .TRUE.")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

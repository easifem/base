!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: AMatVec with y longer than the number of rows
!
! Description:
!   The 3 x 3 matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   is multiplied with x = (1, 2, 3), so A x = (5, 18, 23). y has 4
!   entries. csrMat_AMatVec1 must take the number of rows from the
!   matrix, so it must not read IA(5). y(1:3) gets A x and y(4) keeps
!   its old value.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: AMatVec
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: ax(3) = [5.0_DFP, 18.0_DFP, 23.0_DFP]
!! exact value of A x
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 5, 7], JA=[1, 2, 2, 3, 1, 3])

! Test 1: y = A x with SIZE(y) = 4
BLOCK
  REAL(DFP) :: y(4)
  y = 100.0_DFP
  CALL AMatVec(obj=mat, x=x, y=y)
  CALL OK(MAXVAL(ABS(y(1:3) - ax)) .LT. tol, "y(1:3) = A x")
  CALL OK(y(4) .EQ. 100.0_DFP, "y(4) is not changed")
END BLOCK

! Test 2: y = y + s A x with SIZE(y) = 4
BLOCK
  REAL(DFP) :: y(4)
  y = 1.0_DFP
  CALL AMatVec(obj=mat, x=x, y=y, addContribution=.TRUE._LGT, &
               scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(y(1:3) - (1.0_DFP + 2.0_DFP * ax))) .LT. tol, &
          "y(1:3) = y(1:3) + s A x")
  CALL OK(y(4) .EQ. 1.0_DFP, "add: y(4) is not changed")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main

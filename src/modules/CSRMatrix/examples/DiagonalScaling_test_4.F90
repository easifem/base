!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: DiagonalScaling matches side and OPERATOR without regard to case
!
! Description:
!   The full 2x2 matrix [[4, 2], [6, 9]] is scaled by d = [4, 9]. The
!   stored values are in the order (1, 1), (1, 2), (2, 1), (2, 2).
!   OPERATOR in lower case ("none", "sqrt") and side in mixed case
!   ("lEFT", "rIGHT", "bOTH") must give the same result as upper case.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: DiagonalScaling
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: IA(3) = [1, 3, 5]
INTEGER(I4B), PARAMETER :: JA(4) = [1, 2, 1, 2]
REAL(DFP), PARAMETER :: A0(4) = REAL([4, 2, 6, 9], DFP)
REAL(DFP), PARAMETER :: d(2) = [4.0_DFP, 9.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: LEFT, "none"; row i divided by d(i)
CALL Check("LEFT", "none", A0 / [4.0_DFP, 4.0_DFP, 9.0_DFP, 9.0_DFP])

! Test 2: "lEFT", "sqrt"; row i divided by SQRT(d(i))
CALL Check("lEFT", "sqrt", A0 / [2.0_DFP, 2.0_DFP, 3.0_DFP, 3.0_DFP])

! Test 3: "rIGHT", "None"; column j divided by d(j)
CALL Check("rIGHT", "None", A0 / [4.0_DFP, 9.0_DFP, 4.0_DFP, 9.0_DFP])

! Test 4: "bOTH", "Sqrt"; entry (i, j) divided by SQRT(d(i) d(j))
CALL Check("bOTH", "Sqrt", A0 / [4.0_DFP, 6.0_DFP, 6.0_DFP, 9.0_DFP])

CONTAINS

! Scales the matrix by d and compares the stored values
SUBROUTINE Check(side, op, expected)
  CHARACTER(*), INTENT(IN) :: side
  CHARACTER(*), INTENT(IN) :: op
  REAL(DFP), INTENT(IN) :: expected(:)

  TYPE(CSRMatrix_) :: mat

  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA)
  CALL DiagonalScaling(obj=mat, side=side, diag=d, OPERATOR=op)
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, side//", "//op)
  CALL DEALLOCATE(mat)
END SUBROUTINE Check

END PROGRAM main

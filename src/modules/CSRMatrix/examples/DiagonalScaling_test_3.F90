!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: DiagonalScaling skips zero diagonal entries in every case
!
! Description:
!   The 2x2 matrix [[0, 1], [1, 2]] stores (1, 2), (2, 1) and (2, 2).
!   Row 1 has no stored diagonal entry, so its diagonal is D = [0, 2].
!   For every side (LEFT, RIGHT, BOTH) and operator (SQRT, NONE), an
!   entry whose scale factor is zero must keep its value; no entry may
!   become Inf or NaN. The stored values are checked in the order
!   (1, 2), (2, 1), (2, 2).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: DiagonalScaling
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: IA(3) = [1, 2, 4]
INTEGER(I4B), PARAMETER :: JA(3) = [2, 1, 2]
REAL(DFP), PARAMETER :: A0(3) = [1.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: s2 = SQRT(2.0_DFP)

! Test 1: LEFT, SQRT; row 1 unchanged, row 2 divided by SQRT(2)
CALL Check("LEFT", "SQRT", [1.0_DFP, 1.0_DFP / s2, 2.0_DFP / s2])

! Test 2: LEFT, NONE; row 1 unchanged, row 2 divided by 2
CALL Check("LEFT", "NONE", [1.0_DFP, 0.5_DFP, 1.0_DFP])

! Test 3: RIGHT, SQRT; column 1 unchanged, column 2 divided by SQRT(2)
CALL Check("RIGHT", "SQRT", [1.0_DFP / s2, 1.0_DFP, 2.0_DFP / s2])

! Test 4: RIGHT, NONE; column 1 unchanged, column 2 divided by 2
CALL Check("RIGHT", "NONE", [0.5_DFP, 1.0_DFP, 1.0_DFP])

! Test 5: BOTH, SQRT; only (2, 2) has a nonzero factor, SQRT(4)
CALL Check("BOTH", "SQRT", [1.0_DFP, 1.0_DFP, 1.0_DFP])

! Test 6: BOTH, NONE; only (2, 2) has a nonzero factor, 4
CALL Check("BOTH", "NONE", [1.0_DFP, 1.0_DFP, 0.5_DFP])

CONTAINS

! Scales the matrix by its own diagonal and compares the stored values
SUBROUTINE Check(side, op, expected)
  CHARACTER(*), INTENT(IN) :: side
  CHARACTER(*), INTENT(IN) :: op
  REAL(DFP), INTENT(IN) :: expected(:)

  TYPE(CSRMatrix_) :: mat

  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA)
  CALL DiagonalScaling(obj=mat, side=side, OPERATOR=op)
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, side//", "//op)
  CALL DEALLOCATE(mat)
END SUBROUTINE Check

END PROGRAM main

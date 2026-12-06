!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: DiagonalScaling with a diag that is too short
!
! Description:
!   The full 2x2 matrix [[4, 2], [6, 9]] is scaled by d = [4], which has
!   one entry fewer than nrow = ncol = 2. In a Debug build the routine
!   must print an error message and leave the matrix unchanged, for
!   every side. It must not read d(2).
!
!   This test needs a Debug build; a Release build does not check the
!   size of diag.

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
REAL(DFP), PARAMETER :: d(1) = [4.0_DFP]

! Test 1: LEFT needs SIZE(diag) >= nrow
CALL Check("LEFT")

! Test 2: RIGHT needs SIZE(diag) >= ncol
CALL Check("RIGHT")

! Test 3: BOTH needs SIZE(diag) >= MAX(nrow, ncol)
CALL Check("BOTH")

CONTAINS

! Scales the matrix by the short d and checks that it is unchanged
SUBROUTINE Check(side)
  CHARACTER(*), INTENT(IN) :: side

  TYPE(CSRMatrix_) :: mat

  CALL Initiate(obj=mat, A=A0, IA=IA, JA=JA)
  CALL DiagonalScaling(obj=mat, side=side, diag=d, OPERATOR="NONE")
  CALL OK(ALL(mat%A .EQ. A0), side//": short diag, matrix unchanged")
  CALL DEALLOCATE(mat)
END SUBROUTINE Check

END PROGRAM main

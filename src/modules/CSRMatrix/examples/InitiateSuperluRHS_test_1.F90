!> author: Shion Shimizu
! date: 2026-12-02
! summary: InitiateSuperluRHS copies the right-hand sides to SuperLU
!
! Description:
!   One right-hand side (vector) and two right-hand sides (matrix) are
!   copied to `mat%slu%rhs`. The values, the shape of the solution
!   array `mat%slu%sol` and the flags of B and X are checked. `mat%slu`
!   must be allocated before the call; LinSolve does this on its first
!   call.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: InitiateSuperluRHS
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
REAL(DFP), PARAMETER :: A(7) = [4.0_DFP, 1.0_DFP, 2.0_DFP, 5.0_DFP, &
                                3.0_DFP, 1.0_DFP, 6.0_DFP]
INTEGER(I4B), PARAMETER :: IA(4) = [1, 3, 5, 8]
INTEGER(I4B), PARAMETER :: JA(7) = [1, 3, 1, 2, 1, 2, 3]

! Test 1: one right-hand side
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(3)

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  ALLOCATE (mat%slu)
  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]

  CALL InitiateSuperluRHS(obj=mat, rhs=b)

  CALL OK(mat%slu%isBInitiated .AND. mat%slu%isXInitiated, &
          "one rhs: isBInitiated and isXInitiated")
  CALL OK(ALL(SHAPE(mat%slu%rhs) .EQ. [3, 1]), "one rhs: shape of rhs")
  CALL OK(ALL(SHAPE(mat%slu%sol) .EQ. [3, 1]), "one rhs: shape of sol")
  CALL OK(MAXVAL(ABS(mat%slu%rhs(:, 1) - b)) .LT. tol, &
          "one rhs: values")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: two right-hand sides
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(3, 2)

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  ALLOCATE (mat%slu)
  b(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b(:, 2) = [-1.0_DFP, 0.5_DFP, 4.0_DFP]

  CALL InitiateSuperluRHS(obj=mat, rhs=b)

  CALL OK(mat%slu%isBInitiated .AND. mat%slu%isXInitiated, &
          "two rhs: isBInitiated and isXInitiated")
  CALL OK(ALL(SHAPE(mat%slu%rhs) .EQ. [3, 2]), "two rhs: shape of rhs")
  CALL OK(ALL(SHAPE(mat%slu%sol) .EQ. [3, 2]), "two rhs: shape of sol")
  CALL OK(MAXVAL(ABS(mat%slu%rhs - b)) .LT. tol, "two rhs: values")

  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: InitiateSuperluRHS allocates mat%slu on a fresh matrix
!
! Description:
!   InitiateSuperluRHS is called on a fresh matrix, whose `mat%slu` is
!   null, once with one right-hand side (vector) and once with two
!   (matrix). The routine must allocate `mat%slu` and copy the
!   right-hand sides. Before the fix it read the null pointer and
!   crashed (easifem/base#704).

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
  b = [1.0_DFP, 2.0_DFP, 3.0_DFP]

  CALL InitiateSuperluRHS(obj=mat, rhs=b)

  CALL OK(ASSOCIATED(mat%slu), "one rhs: slu is allocated")
  CALL OK(mat%slu%isBInitiated .AND. mat%slu%isXInitiated, &
          "one rhs: isBInitiated and isXInitiated")
  CALL OK(MAXVAL(ABS(mat%slu%rhs(:, 1) - b)) .LT. tol, &
          "one rhs: values")

  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: two right-hand sides
BLOCK
  TYPE(CSRMatrix_) :: mat
  REAL(DFP) :: b(3, 2)

  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA)
  b(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b(:, 2) = [-1.0_DFP, 0.5_DFP, 4.0_DFP]

  CALL InitiateSuperluRHS(obj=mat, rhs=b)

  CALL OK(ASSOCIATED(mat%slu), "two rhs: slu is allocated")
  CALL OK(mat%slu%isBInitiated .AND. mat%slu%isXInitiated, &
          "two rhs: isBInitiated and isXInitiated")
  CALL OK(MAXVAL(ABS(mat%slu%rhs - b)) .LT. tol, "two rhs: values")

  CALL DEALLOCATE(mat)
END BLOCK

END PROGRAM main

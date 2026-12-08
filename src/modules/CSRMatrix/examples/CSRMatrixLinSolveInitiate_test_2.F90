!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: CSRMatrixLinSolveInitiate with a W that is already allocated
!
! Description:
!   Regression test of issue 694. Before the fix, ipar(4) and W were
!   set only when W was not allocated. With an allocated W, ipar(4)
!   was undefined, and W kept a size that did not fit the solver.
!   Now ipar(4) is always the workspace size of the solver. W grows
!   when it is too small, and keeps its size when it is large enough.

PROGRAM main
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10

! Test 1: W allocated with the CG size, new ipar
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  ALLOCATE (W(5 * n))
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n)
  CALL OK(ipar(4) .EQ. 5 * n, "allocated W, CG: ipar(4) is set")
  CALL OK(SIZE(W) .EQ. 5 * n, "allocated W, CG: W keeps its size")
END BLOCK

! Test 2: W too small for the new solver grows
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n)
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%bicgstab)
  CALL OK(ipar(4) .EQ. 8 * n, "CG then BiCGStab: ipar(4) = 8 n")
  CALL OK(SIZE(W) .GE. ipar(4), "CG then BiCGStab: W grows")
END BLOCK

! Test 3: W larger than needed is not reallocated
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  ALLOCATE (W(20 * n))
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n)
  CALL OK(ipar(4) .EQ. 5 * n, "large W, CG: ipar(4) = 5 n")
  CALL OK(SIZE(W) .EQ. 20 * n, "large W, CG: W keeps its size")
END BLOCK

END PROGRAM main

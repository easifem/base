!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: CSRMatrixLinSolveInitiate with a solver of unknown workspace
!
! Description:
!   Regression test of issue 695. For a solver code without a known
!   workspace size, such as TypeSolverNameOpt%cgs, the size was
!   undefined: ipar(4) and SIZE(W) were random. Now the routine
!   prints an error on stderr and gives a zero size. The error
!   message in the output is expected.

PROGRAM main
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10

! Test 1: CGS has no known workspace size
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cgs)
  CALL OK(ipar(4) .EQ. 0, "cgs: ipar(4) is 0")
  CALL OK(ALLOCATED(W), "cgs: W is allocated")
  CALL OK(SIZE(W) .EQ. 0, "cgs: W has size 0")
END BLOCK

! Test 2: a known solver after an unknown one gets its size
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%minres)
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cg)
  CALL OK(ipar(4) .EQ. 5 * n, "minres then cg: ipar(4) = 5 n")
  CALL OK(SIZE(W) .GE. 5 * n, "minres then cg: W grows to 5 n")
END BLOCK

END PROGRAM main

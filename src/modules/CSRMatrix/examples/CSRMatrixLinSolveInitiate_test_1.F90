!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: CSRMatrixLinSolveInitiate sets ipar, fpar and the workspace
!
! Description:
!   The parameters of the iterative solvers are set with the default
!   options and with given options. The code of the preconditioner
!   (ipar(2)), the stopping test (ipar(3)), the size of the workspace
!   (ipar(4) and SIZE(W)), the Krylov subspace size (ipar(5)), the
!   maximum number of matrix-vector products (ipar(6)) and the
!   tolerances (fpar(1), fpar(2)) are checked.

PROGRAM main
USE BaseType, ONLY: TypeConvergenceOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: default options (CG solver)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n)
  CALL OK(ipar(2) .EQ. 0, "default: no preconditioner")
  CALL OK(ipar(3) .EQ. 2, "default: residual relative to rhs")
  CALL OK(ipar(4) .EQ. 5 * n, "default: CG workspace size in ipar(4)")
  CALL OK(SIZE(W) .EQ. 5 * n, "default: CG workspace size of W")
  CALL OK(ipar(5) .EQ. 5, "default: Krylov subspace size")
  CALL OK(ipar(6) .EQ. -1, "default: no limit on iterations")
  CALL OK(ABS(fpar(1) - 1.0E-10_DFP) .LT. tol, "default: rtol")
  CALL OK(ABS(fpar(2) - 1.0E-10_DFP) .LT. tol, "default: atol")
END BLOCK

! Test 2: given options (GMRES solver)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  INTEGER(I4B), PARAMETER :: m = 8
  INTEGER(I4B) :: wsize

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    solverName=TypeSolverNameOpt%gmres, &
    preconditionOption=TypePrecondOpt%NONE, &
    convergenceIn=TypeConvergenceOpt%res, &
    convergenceType=TypeConvergenceOpt%relative, &
    maxIter=50, KrylovSubspaceSize=m, rtol=1.0E-8_DFP, &
    atol=1.0E-12_DFP, relativeToRHS=.FALSE._LGT)

  wsize = (n + 3) * (m + 2) + (m + 1) * m / 2
  CALL OK(ipar(3) .EQ. 1, "gmres: residual relative to r0")
  CALL OK(ipar(4) .EQ. wsize, "gmres: workspace size in ipar(4)")
  CALL OK(SIZE(W) .EQ. wsize, "gmres: workspace size of W")
  CALL OK(ipar(5) .EQ. m, "gmres: Krylov subspace size")
  CALL OK(ipar(6) .EQ. 50, "gmres: maxIter")
  CALL OK(ABS(fpar(1) - 1.0E-8_DFP) .LT. tol, "gmres: rtol")
  CALL OK(ABS(fpar(2) - 1.0E-12_DFP) .LT. tol, "gmres: atol")
END BLOCK

! Test 3: BiCGStab workspace and the test on the solution
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    solverName=TypeSolverNameOpt%bicgstab, &
    convergenceIn=TypeConvergenceOpt%sol)
  CALL OK(ipar(3) .EQ. -2, "bicgstab: solution relative to rhs")
  CALL OK(ipar(4) .EQ. 8 * n, "bicgstab: workspace size in ipar(4)")
  CALL OK(SIZE(W) .EQ. 8 * n, "bicgstab: workspace size of W")
END BLOCK

! Test 4: codes of the stopping test
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    convergenceIn=TypeConvergenceOpt%sol, relativeToRHS=.FALSE._LGT)
  CALL OK(ipar(3) .EQ. -1, "solution, relative, not to rhs")

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    convergenceType=TypeConvergenceOpt%absolute)
  CALL OK(ipar(3) .EQ. 1, "residual, absolute")
END BLOCK

! Test 5: code of the preconditioner
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    preconditionOption=TypePrecondOpt%left)
  CALL OK(ipar(2) .EQ. 1, "left preconditioner")

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    preconditionOption=TypePrecondOpt%right)
  CALL OK(ipar(2) .EQ. 2, "right preconditioner")

  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, &
    preconditionOption=TypePrecondOpt%both)
  CALL OK(ipar(2) .EQ. 3, "left and right preconditioner")
END BLOCK

END PROGRAM main

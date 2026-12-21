!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Control the accuracy and handle a solve that does not converge
!
! This tutorial finds the four smallest eigenvalues of the matrix of tutorial
! 1 without the shift-invert mode. This is a slow case, so it shows the
! effect of the settings:
!
! - tol: relative accuracy of the eigenvalues
! - ncv: number of basis vectors. More vectors need more memory, but fewer
!   products.
! - maxIter: largest number of restart iterations
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: SymLanczos_
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 100 ! size of the matrix
INTEGER(I4B), PARAMETER :: nev = 4 ! number of wanted eigenvalues
TYPE(SymLanczos_) :: solver
REAL(DFP) :: d(nev), bounds(nev), exact(nev)
INTEGER(I4B) :: i, info, nconv

exact = [(2.0_DFP - 2.0_DFP * COS(i * Pi / (n + 1)), i=1, nev)]

CALL Display("## Step 1: machine precision, the default")

CALL Initiate(solver, n, nev, which="SA", maxIter=1000_I4B)
CALL Solve(solver, applyA=ApplyA)
CALL ShowResult()

CALL Display("## Step 2: a larger tolerance needs fewer products")

CALL Initiate(solver, n, nev, which="SA", maxIter=1000_I4B, &
              tol=1.0E-4_DFP)
CALL Solve(solver, applyA=ApplyA)
CALL ShowResult()

CALL Display("## Step 3: more basis vectors need fewer products")

CALL Initiate(solver, n, nev, which="SA", maxIter=1000_I4B, ncv=40_I4B)
CALL Solve(solver, applyA=ApplyA)
CALL ShowResult()

CALL Display("## Step 4: too few iterations")

! info is 1 if maxIter is reached. This is not an error: the eigenvalues that
! converged are correct, and GetEigenPairs returns them. A negative info is an
! error.
CALL Initiate(solver, n, nev, which="SA", maxIter=27_I4B)
CALL Solve(solver, applyA=ApplyA)
CALL ShowResult()

CALL Display("## Step 5: a wrong argument")

! The solver needs more basis vectors than wanted eigenvalues. Initiate sets
! info to -3, and Solve then returns at once.
CALL Initiate(solver, n, nev, ncv=2_I4B)
CALL Solve(solver, applyA=ApplyA)
CALL Display(val=solver%info, msg="info = ")

CONTAINS

! Display the result of the last solve
SUBROUTINE ShowResult()
  CALL Display(val=solver%info, msg="info = ")
  CALL Display(val=solver%numOp, msg="products with the matrix = ")
  ! Only the first numConverged entries of d and bounds are set
  nconv = solver%numConverged
  CALL Display(val=nconv, msg="converged eigenvalues = ")
  IF (nconv .EQ. 0) RETURN
  CALL GetEigenPairs(solver, d, bounds=bounds, info=info)
  CALL Display(val=d(1:nconv), msg="eigenvalues", orient="row", &
               full=.TRUE.)
  ! The solver estimates the error, without knowing the exact values
  CALL Display(val=MAXVAL(bounds(1:nconv)), msg="estimated error = ")
  IF (nconv .EQ. nev) &
    CALL Display(val=MAXVAL(ABS(d - exact)), msg="true error = ")
END SUBROUTINE ShowResult

! y = A x. The solver calls this procedure, it never sees the matrix.
SUBROUTINE ApplyA(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = 2.0_DFP * x
  y(2:n) = y(2:n) - x(1:n - 1)
  y(1:n - 1) = y(1:n - 1) - x(2:n)
END SUBROUTINE ApplyA

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Find the largest eigenvalues of a symmetric matrix
!
! The matrix has 100 rows:
!
!   A = |  2 -1       |
!       | -1  2 -1    |
!       |    -1  2 -1 |
!       |       . . . |
!
! Its eigenvalues are 2 - 2 cos(k pi / (n + 1)), k = 1, ..., n. The program
! finds the four largest ones, and their eigenvectors.
!
! The solver does not need the matrix. It needs a procedure that multiplies
! the matrix with a vector. There are three steps:
!
! 1. Initiate sets the size and says which eigenvalues are wanted.
! 2. Solve runs the Lanczos method.
! 3. GetEigenPairs returns the eigenvalues and the eigenvectors.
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
REAL(DFP) :: d(nev), z(n, nev), exact(nev), y(n), res(nev)
INTEGER(I4B) :: i, info

CALL Display("## Step 1: set the problem")

! "LA" means the largest algebraic values. Other choices are "SA" (smallest
! algebraic), "LM" and "SM" (largest and smallest magnitude), and "BE" (from
! both ends).
CALL Initiate(solver, n, nev, which="LA")
CALL Display(val=solver%ncv, msg="number of basis vectors = ")

CALL Display("## Step 2: solve")

CALL Solve(solver, applyA=ApplyA)
CALL Display(val=solver%info, msg="info, 0 is success = ")
CALL Display(val=solver%numConverged, msg="converged eigenvalues = ")
CALL Display(val=solver%numOp, msg="products with the matrix = ")

CALL Display("## Step 3: get the result")

! The eigenvalues are in ascending order, column i of z belongs to d(i).
! Without z, only the eigenvalues are computed.
CALL GetEigenPairs(solver, d, z, info=info)
CALL Display(val=info, msg="info, 0 is success = ")
exact = [(2.0_DFP - 2.0_DFP * COS(i * Pi / (n + 1)), i=n - nev + 1, n)]
CALL Display(val=d, msg="eigenvalues", orient="row", full=.TRUE.)
CALL Display(val=exact, msg="exact", orient="row", full=.TRUE.)

CALL Display("## Step 4: check the result")

! The residual A z - d z should be close to zero
DO i = 1, nev
  CALL ApplyA(z(:, i), y)
  res(i) = MAXVAL(ABS(y - d(i) * z(:, i)))
END DO
CALL Display(val=MAXVAL(res) .LT. 1.0E-10_DFP, &
             msg="residuals are below 1.0E-10 = ")

CONTAINS

! y = A x. The solver calls this procedure, it never sees the matrix.
SUBROUTINE ApplyA(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = 2.0_DFP * x
  y(2:n) = y(2:n) - x(1:n - 1)
  y(1:n - 1) = y(1:n - 1) - x(2:n)
END SUBROUTINE ApplyA

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a linear system with CG and GMRES
!
! The matrix has 10 rows and only three diagonals:
!
!   A = | d u       |
!       | l d u     |
!       |   l d u   |
!       |     . . . |
!
! The solvers do not know the matrix. A solver returns when it needs a
! product, and ipar(1) tells which one. The program computes the product and
! calls the solver again. This is called reverse communication. The docblock
! of SolverState_ describes all values of ipar and fpar.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CG
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: GMRES
USE Sparsekit, ONLY: SolverState_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10 ! number of unknowns
INTEGER(I4B), PARAMETER :: m = 10 ! size of the Krylov subspace of GMRES
REAL(DFP) :: a(3*n), rhs(n), sol(n), exact(n), fpar(16)
REAL(DFP) :: wcg(5*n) ! work array for CG
REAL(DFP) :: wgm(n*(m + 2) + m*(m + 1)/2 + 3*m + 2) ! work array for GMRES
INTEGER(I4B) :: ja(3*n), ia(n + 1), ipar(16)
TYPE(SolverState_) :: cgState, gmresState

! Choose the solution first, to check the solvers: all unknowns are 1
exact = 1.0_DFP

CALL Display("## Step 1: CG for a symmetric positive definite matrix")

! Set the matrix, and compute the right-hand side
CALL SetMatrix(lower=-1.0_DFP, diag=2.0_DFP, upper=-1.0_DFP)
CALL CSRMatVec(n, exact, rhs, a, ja, ia)
CALL Display(val=rhs, msg="rhs", orient="row", full=.TRUE.)

! Set the parameters, and start from zero
CALL SetParameters(SIZE(wcg))
sol = 0.0_DFP

DO
  CALL CG(n, rhs, sol, ipar, fpar, wcg, cgState)
  ! 1 means: compute a product with the matrix. Other values end the loop,
  ! because there is no preconditioner.
  IF (ipar(1) .NE. 1) EXIT
  ! The input vector starts at wcg(ipar(8)), the result at wcg(ipar(9))
  CALL CSRMatVec(n, wcg(ipar(8):), wcg(ipar(9):), a, ja, ia)
END DO
CALL ShowResult("CG")

CALL Display("## Step 2: GMRES for a nonsymmetric matrix")

CALL SetMatrix(lower=-1.5_DFP, diag=2.0_DFP, upper=-0.5_DFP)
CALL CSRMatVec(n, exact, rhs, a, ja, ia)
CALL Display(val=rhs, msg="rhs", orient="row", full=.TRUE.)

! GMRES also needs the size of the Krylov subspace
CALL SetParameters(SIZE(wgm))
ipar(5) = m
sol = 0.0_DFP

DO
  CALL GMRES(n, rhs, sol, ipar, fpar, wgm, gmresState)
  IF (ipar(1) .NE. 1) EXIT
  CALL CSRMatVec(n, wgm(ipar(8):), wgm(ipar(9):), a, ja, ia)
END DO
CALL ShowResult("GMRES")

CONTAINS

! Store the matrix with the three diagonals in CSR format
SUBROUTINE SetMatrix(lower, diag, upper)
  REAL(DFP), INTENT(IN) :: lower, diag, upper
  INTEGER(I4B) :: i, k
  k = 1
  DO i = 1, n
    ia(i) = k
    IF (i .GT. 1) CALL AddElement(k, i - 1, lower)
    CALL AddElement(k, i, diag)
    IF (i .LT. n) CALL AddElement(k, i + 1, upper)
  END DO
  ia(n + 1) = k
END SUBROUTINE SetMatrix

! Add an element at position k, and move k to the next position
SUBROUTINE AddElement(k, col, val)
  INTEGER(I4B), INTENT(INOUT) :: k
  INTEGER(I4B), INTENT(IN) :: col
  REAL(DFP), INTENT(IN) :: val
  ja(k) = col
  a(k) = val
  k = k + 1
END SUBROUTINE AddElement

! Set the parameters of a new solve
SUBROUTINE SetParameters(wsize)
  INTEGER(I4B), INTENT(IN) :: wsize
  ipar = 0
  fpar = 0.0_DFP
  ipar(2) = 0 ! no preconditioner
  ipar(3) = 1 ! compare the residual with the initial residual
  ipar(4) = wsize ! size of the work array
  ipar(6) = 100 ! maximum number of products
  fpar(1) = 1.0E-10_DFP ! relative tolerance
END SUBROUTINE SetParameters

! Display the result of the last solve
SUBROUTINE ShowResult(name)
  CHARACTER(*), INTENT(IN) :: name
  CALL Display(val=ipar(1), msg=name//": status, 0 is success = ")
  CALL Display(val=ipar(7), msg=name//": number of products = ")
  CALL Display(val=MAXVAL(ABS(sol - exact)) .LT. 1.0E-8_DFP, &
    msg=name//": error is below 1.0E-8 = ")
  CALL Display(val=sol, msg="sol", orient="row", full=.TRUE.)
END SUBROUTINE ShowResult

END PROGRAM main

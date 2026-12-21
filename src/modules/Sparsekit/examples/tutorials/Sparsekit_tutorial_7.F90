!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Use ILUT as a preconditioner for GMRES
!
! The unknowns are on a grid with 20 x 20 points. Each point is connected to
! its neighbours. The matrix comes from finite differences for diffusion with
! a flow in the x direction, so it is not symmetric.
!
! A preconditioner is an approximate solver for the system. ILUT computes
! approximate factors L and U. The solver then needs fewer iterations.
! Read tutorial 6 first.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: GMRES
USE Sparsekit, ONLY: ILUT
USE Sparsekit, ONLY: LUSolve
USE Sparsekit, ONLY: SolverState_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: m = 20 ! number of points in x and in y
INTEGER(I4B), PARAMETER :: n = m*m ! number of unknowns
INTEGER(I4B), PARAMETER :: mk = 20 ! size of the Krylov subspace
INTEGER(I4B), PARAMETER :: lfil = 5 ! elements to keep in a row of L or U
INTEGER(I4B), PARAMETER :: iwk = n + 1 + 2*lfil*n ! largest size of L and U
REAL(DFP), PARAMETER :: droptol = 1.0E-3_DFP ! drop tolerance

REAL(DFP) :: a(5*n), rhs(n), sol(n), exact(n)
REAL(DFP) :: alu(iwk), wilu(n + 1), fpar(16)
REAL(DFP) :: w(n*(mk + 2) + mk*(mk + 1)/2 + 3*mk + 2)
INTEGER(I4B) :: ja(5*n), ia(n + 1), jlu(iwk), ju(n), jw(2*n), ipar(16)
INTEGER(I4B) :: ierr
TYPE(SolverState_) :: state

CALL Display("## Step 1: set the matrix and the right-hand side")

CALL SetMatrix()
CALL Display(val=n, msg="number of unknowns = ")
CALL Display(val=ia(n + 1) - 1, msg="elements of A = ")

! Choose the solution first, to check the solver: all unknowns are 1
exact = 1.0_DFP
CALL CSRMatVec(n, exact, rhs, a, ja, ia)

CALL Display("## Step 2: GMRES without a preconditioner")

CALL Solve(0)

CALL Display("## Step 3: compute the factors with ILUT")

! The routine removes small elements, and keeps at most lfil elements in
! each row of L and of U. A larger lfil and a smaller droptol give better
! factors, but they need more memory and time.
CALL ILUT(n, a, ja, ia, lfil, droptol, alu, jlu, ju, iwk, wilu, jw, ierr)
IF (ierr .NE. 0) ERROR STOP "ILUT failed"

! The factors are in MSR format. jlu(n + 1) is one position after the last
! element, and position n + 1 is not used.
CALL Display(val=jlu(n + 1) - 2, msg="elements of L and U = ")

CALL Display("## Step 4: GMRES with the preconditioner")

CALL Solve(2)

CONTAINS

! Solve the system with GMRES, and display the result.
! precond is 0 for no preconditioner, and 2 for a right preconditioner.
SUBROUTINE Solve(precond)
  INTEGER(I4B), INTENT(IN) :: precond
  INTEGER(I4B) :: i, o

  ipar = 0
  fpar = 0.0_DFP
  ipar(2) = precond
  ipar(3) = 1 ! compare the residual with the initial residual
  ipar(4) = SIZE(w) ! size of the work array
  ipar(5) = mk ! size of the Krylov subspace
  ipar(6) = 1000 ! maximum number of products
  fpar(1) = 1.0E-10_DFP ! relative tolerance
  sol = 0.0_DFP

  DO
    CALL GMRES(n, rhs, sol, ipar, fpar, w, state)
    i = ipar(8) ! start of the input vector in w
    o = ipar(9) ! start of the result in w
    SELECT CASE (ipar(1))
    CASE (1)
      ! Product with the matrix
      CALL CSRMatVec(n, w(i:), w(o:), a, ja, ia)
    CASE (5)
      ! Right preconditioner: solve L U v = u
      CALL LUSolve(n, w(i), w(o), alu, jlu, ju)
    CASE DEFAULT
      EXIT
    END SELECT
  END DO

  CALL Display(val=ipar(1), msg="status, 0 is success = ")
  CALL Display(val=ipar(7), msg="number of products = ")
  CALL Display(val=MAXVAL(ABS(sol - exact)) .LT. 1.0E-7_DFP, &
    msg="error is below 1.0E-7 = ")
END SUBROUTINE Solve

! Store the matrix in CSR format, row by row
SUBROUTINE SetMatrix()
  INTEGER(I4B) :: ix, iy, i, k
  k = 1
  DO iy = 1, m
    DO ix = 1, m
      i = (iy - 1)*m + ix ! number of this point
      ia(i) = k
      ! The columns are in increasing order
      IF (iy .GT. 1) CALL AddElement(k, i - m, -1.0_DFP)
      IF (ix .GT. 1) CALL AddElement(k, i - 1, -1.4_DFP)
      CALL AddElement(k, i, 4.0_DFP)
      IF (ix .LT. m) CALL AddElement(k, i + 1, -0.6_DFP)
      IF (iy .LT. m) CALL AddElement(k, i + m, -1.0_DFP)
    END DO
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

END PROGRAM main

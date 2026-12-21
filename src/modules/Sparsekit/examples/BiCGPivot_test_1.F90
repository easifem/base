!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a system with BiCG and partial pivoting

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: BiCGPivot
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRTransposeMatVec
USE Sparsekit, ONLY: SolverState_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 4 1 0 |   rhs = |  6 |   solution = | 1 |
!     | 2 9 1 |         | 23 |              | 2 |
!     | 0 1 2 |         |  8 |              | 3 |
REAL(DFP) :: a(7), rhs(3), sol(3), fpar(16), w(33)
INTEGER(I4B) :: ja(7), ia(4), ipar(16)
TYPE(SolverState_) :: state

a = [4.0_DFP, 1.0_DFP, 2.0_DFP, 9.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]
rhs = [6.0_DFP, 23.0_DFP, 8.0_DFP]

! Test 1: no preconditioner, start from zero
CALL SetParameters()
sol = 0.0_DFP
CALL Solve()
CALL OK(ipar(1) .EQ. 0, "converged")
CALL OK(ALL(ABS(sol - [1, 2, 3]) .LT. 1.0E-8_DFP), "solution")

! Test 2: both preconditioners are the diagonal matrix (2, 3, 1)
CALL SetParameters()
ipar(2) = 3
sol = 0.0_DFP
CALL Solve()
CALL OK(ipar(1) .EQ. 0, "preconditioners: converged")
CALL OK(ALL(ABS(sol - [1, 2, 3]) .LT. 1.0E-8_DFP), &
        "preconditioners: solution")

! Test 3: start from the solution
CALL SetParameters()
sol = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL Solve()
CALL OK(ipar(1) .EQ. 0, "exact initial guess: converged")
CALL OK(ALL(ABS(sol - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "exact initial guess: solution")

! Test 4: two products are not enough
CALL SetParameters()
ipar(6) = 2
sol = 0.0_DFP
CALL Solve()
CALL OK(ipar(1) .EQ. -1, "too many products")

! Test 5: the work array is too small
CALL SetParameters()
ipar(4) = 32
CALL Solve()
CALL OK(ipar(1) .EQ. -2, "work array too small")
CALL OK(ipar(4) .EQ. 33, "work array too small: size it needs")

! Test 6: both tolerances are zero
CALL SetParameters()
fpar(1) = 0.0_DFP
CALL Solve()
CALL OK(ipar(1) .EQ. -4, "wrong tolerances")

CONTAINS

! Set the parameters before each solve
SUBROUTINE SetParameters()
  ipar = 0
  fpar = 0.0_DFP
  ipar(3) = 1 ! compare the residual with the initial residual
  ipar(4) = SIZE(w)
  ipar(6) = 50 ! maximum number of products
  fpar(1) = 1.0E-10_DFP ! relative tolerance
END SUBROUTINE SetParameters

! Call the solver and do the task it asks for, until it stops
SUBROUTINE Solve()
  REAL(DFP), PARAMETER :: diag(3) = [2.0_DFP, 3.0_DFP, 1.0_DFP]
  INTEGER(I4B) :: i, o
  DO
    CALL BiCGPivot(3, rhs, sol, ipar, fpar, w, state)
    i = ipar(8) ! start of the input vector in w
    o = ipar(9) ! start of the output vector in w
    SELECT CASE (ipar(1))
    CASE (1)
      CALL CSRMatVec(3, w(i:), w(o:), a, ja, ia)
    CASE (2)
      CALL CSRTransposeMatVec(3, w(i:), w(o:), a, ja, ia)
    CASE (3:6)
      w(o:o + 2) = w(i:i + 2)/diag
    CASE DEFAULT
      EXIT
    END SELECT
  END DO
END SUBROUTINE Solve

END PROGRAM main

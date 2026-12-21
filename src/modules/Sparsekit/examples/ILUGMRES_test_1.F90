!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a system with preconditioned GMRES

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ILU0
USE Sparsekit, ONLY: ILUGMRES
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 2 1 1 |
!     | 4 4 0 |
!     | 2 0 5 |
! The solution is (1, 2, 3)
REAL(DFP) :: a(7), alu(8), rhs(3), sol(3), vv(3, 4)
INTEGER(I4B) :: ja(7), ia(4), jlu(8), ju(3), iw(3), ierr

a = [2.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP, 4.0_DFP, 2.0_DFP, 5.0_DFP]
ja = [1, 2, 3, 1, 2, 1, 3]
ia = [1, 4, 6, 8]

! The preconditioner is ILU(0)
CALL ILU0(3, a, ja, ia, alu, jlu, ju, iw, ierr)

! Test 1: start from zero
rhs = [7.0_DFP, 12.0_DFP, 17.0_DFP]
sol = 0.0_DFP
CALL ILUGMRES(3, 3, rhs, sol, vv, 1.0E-10_DFP, 20, 0, a, ja, ia, alu, jlu, &
  ju, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(sol - [1, 2, 3]) .LT. 1.0E-8_DFP), "solution")

! Test 2: start from the solution. rhs changed in test 1, so set it again.
rhs = [7.0_DFP, 12.0_DFP, 17.0_DFP]
sol = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL ILUGMRES(3, 3, rhs, sol, vv, 1.0E-10_DFP, 20, 0, a, ja, ia, alu, jlu, &
  ju, ierr)
CALL OK(ierr .EQ. -1, "exact initial guess: the residual is zero")
CALL OK(ALL(ABS(sol - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "exact initial guess: solution")

! Test 3: one iteration is not enough
sol = 0.0_DFP
CALL ILUGMRES(3, 3, rhs, sol, vv, 1.0E-10_DFP, 1, 0, a, ja, ia, alu, jlu, &
  ju, ierr)
CALL OK(ierr .EQ. 1, "too few iterations")

! Test 4: the largest size of the Krylov subspace is 50
CALL ILUGMRES(3, 51, rhs, sol, vv, 1.0E-10_DFP, 20, 0, a, ja, ia, alu, jlu, &
  ju, ierr)
CALL OK(ierr .EQ. -2, "Krylov subspace too large")

! Test 5: restarts after every two steps. The preconditioner is the
! diagonal, so one cycle does not solve the system.
BLOCK
  REAL(DFP) :: diag(3), dlu(8)
  INTEGER(I4B) :: jd(3), id(4), jdlu(8), jdu(3)

  diag = [2.0_DFP, 4.0_DFP, 5.0_DFP]
  jd = [1, 2, 3]
  id = [1, 2, 3, 4]
  CALL ILU0(3, diag, jd, id, dlu, jdlu, jdu, iw, ierr)

  rhs = [7.0_DFP, 12.0_DFP, 17.0_DFP]
  sol = 0.0_DFP
  CALL ILUGMRES(3, 2, rhs, sol, vv, 1.0E-10_DFP, 2, 0, a, ja, ia, &
                dlu, jdlu, jdu, ierr)
  CALL OK(ierr .EQ. 1, "one cycle is not enough")

  rhs = [7.0_DFP, 12.0_DFP, 17.0_DFP]
  sol = 0.0_DFP
  CALL ILUGMRES(3, 2, rhs, sol, vv, 1.0E-10_DFP, 500, 0, a, ja, ia, &
                dlu, jdlu, jdu, ierr)
  CALL OK(ierr .EQ. 0, "restarts: success")
  CALL OK(ALL(ABS(sol - [1, 2, 3]) .LT. 1.0E-8_DFP), "restarts: solution")
END BLOCK

! Test 6: a zero matrix is singular
a = 0.0_DFP
rhs = [7.0_DFP, 12.0_DFP, 17.0_DFP]
sol = 0.0_DFP
CALL ILUGMRES(3, 3, rhs, sol, vv, 1.0E-10_DFP, 20, 0, a, ja, ia, alu, jlu, &
  ju, ierr)
CALL OK(ierr .EQ. -3, "singular matrix")

END PROGRAM main

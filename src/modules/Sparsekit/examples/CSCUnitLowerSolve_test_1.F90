!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a unit lower triangular system in CSC format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCUnitLowerSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: al(3), x(n), y(n)
INTEGER(I4B) :: jal(3), ial(n + 1)

! The matrix `L` in the first test is
!   | 1 0 0 |
!   | 2 1 0 |
!   | 3 4 1 |
! `al` does not contain the ones on the diagonal.

! Test 1: the right-hand side belongs to the solution (1, 2, 3)
al = [2.0_DFP, 3.0_DFP, 4.0_DFP]
jal = [2, 3, 3]
ial = [1, 3, 4, 4]
y = [1.0_DFP, 4.0_DFP, 14.0_DFP]
CALL CSCUnitLowerSolve(n, x, y, al, jal, ial)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution")

! Test 2: without off-diagonal elements the solution is y
ial = 1
CALL CSCUnitLowerSolve(n, x, y, al, jal, ial)
CALL OK(ALL(ABS(x - [1.0_DFP, 4.0_DFP, 14.0_DFP]) .LT. tol), &
        "identity matrix")

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a unit upper triangular system in CSC format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCUnitUpperSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: au(3), x(n), y(n)
INTEGER(I4B) :: jau(3), iau(n + 1)

! The matrix `U` in the first test is
!   | 1 2 3 |
!   | 0 1 4 |
!   | 0 0 1 |
! `au` does not contain the ones on the diagonal.

! Test 1: the right-hand side belongs to the solution (1, 2, 3)
au = [2.0_DFP, 3.0_DFP, 4.0_DFP]
jau = [1, 1, 2]
iau = [1, 1, 2, 4]
y = [14.0_DFP, 14.0_DFP, 3.0_DFP]
CALL CSCUnitUpperSolve(n, x, y, au, jau, iau)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution")

! Test 2: without off-diagonal elements the solution is y
iau = 1
CALL CSCUnitUpperSolve(n, x, y, au, jau, iau)
CALL OK(ALL(ABS(x - [14.0_DFP, 14.0_DFP, 3.0_DFP]) .LT. tol), &
        "identity matrix")

END PROGRAM main

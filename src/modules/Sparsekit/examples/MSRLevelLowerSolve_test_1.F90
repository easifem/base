!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a lower triangular system in MSR format by levels

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRLevelLowerSolve
USE Sparsekit, ONLY: MSRLowerSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: al(8), x(n), y(n), z(n)
INTEGER(I4B) :: jal(8), lev(n), ilev(3)

! The matrix `L` in the tests is
!   | 2 0 0 0 |
!   | 0 4 0 0 |
!   | 1 0 5 0 |
!   | 3 1 0 2 |
! Rows 1 and 2 form level 1. Rows 3 and 4 form level 2.

al(1:n) = [2.0_DFP, 4.0_DFP, 5.0_DFP, 2.0_DFP]
al(n + 1:) = [0.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP]
jal = [6, 6, 6, 7, 9, 1, 1, 2]
! The routine needs the inverted diagonal
al(1:n) = 1.0_DFP / al(1:n)
y = [2.0_DFP, 8.0_DFP, 16.0_DFP, 13.0_DFP]
ilev = [1, 3, 5]

! Test 1: the right-hand side belongs to the solution (1, 2, 3, 4)
lev = [1, 2, 3, 4]
CALL MSRLevelLowerSolve(n, x, y, al, jal, 2, lev, ilev)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
        "solution")

! Test 2: the order of the rows inside a level does not matter
lev = [2, 1, 4, 3]
x = 0.0_DFP
CALL MSRLevelLowerSolve(n, x, y, al, jal, 2, lev, ilev)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]) .LT. tol), &
        "other order inside the levels")

! Test 3: MSRLowerSolve gives the same solution
CALL MSRLowerSolve(n, z, y, al, jal)
CALL OK(ALL(ABS(x - z) .LT. tol), "equals MSRLowerSolve")

END PROGRAM main

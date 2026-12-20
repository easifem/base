!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve a lower triangular system in MSR format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRLowerSolve
USE Sparsekit, ONLY: MSRMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: al(7), x(n), y(n), z(n)
INTEGER(I4B) :: jal(7)

! The matrix `L` in the first test is
!   | 2 0 0 |
!   | 1 4 0 |
!   | 3 2 5 |

! Test 1: the right-hand side belongs to the solution (1, 2, 3)
al = [2.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP, 2.0_DFP]
jal = [5, 5, 6, 8, 1, 1, 2]
y = [2.0_DFP, 9.0_DFP, 22.0_DFP]

! The product needs the diagonal itself, so compute it first
x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL MSRMatVec(n, x, z, al, jal)
CALL OK(ALL(ABS(z - y) .LT. tol), "right-hand side equals the product")

! The routine needs the inverted diagonal
al(1:n) = 1.0_DFP / al(1:n)
x = 0.0_DFP
CALL MSRLowerSolve(n, x, y, al, jal)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution")

! Test 2: only the diagonal (2, 4, 5)
jal(1:n + 1) = n + 2
y = [2.0_DFP, 8.0_DFP, 15.0_DFP]
CALL MSRLowerSolve(n, x, y, al, jal)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "diagonal matrix")

END PROGRAM main

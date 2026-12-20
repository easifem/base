!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Solve an upper triangular system in MSR format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRMatVec
USE Sparsekit, ONLY: MSRUpperSolve
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: au(7), x(n), y(n), z(n)
INTEGER(I4B) :: jau(7)

! The matrix `U` in the first test is
!   | 2 1 3 |
!   | 0 4 2 |
!   | 0 0 5 |

! Test 1: the right-hand side belongs to the solution (1, 2, 3)
au = [2.0_DFP, 4.0_DFP, 5.0_DFP, 0.0_DFP, 1.0_DFP, 3.0_DFP, 2.0_DFP]
jau = [5, 7, 8, 8, 2, 3, 3]
y = [13.0_DFP, 14.0_DFP, 15.0_DFP]

! The product needs the diagonal itself, so compute it first
x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL MSRMatVec(n, x, z, au, jau)
CALL OK(ALL(ABS(z - y) .LT. tol), "right-hand side equals the product")

! The routine needs the inverted diagonal
au(1:n) = 1.0_DFP / au(1:n)
x = 0.0_DFP
CALL MSRUpperSolve(n, x, y, au, jau)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "solution")

! Test 2: only the diagonal (2, 4, 5)
jau(1:n + 1) = n + 2
y = [2.0_DFP, 8.0_DFP, 15.0_DFP]
CALL MSRUpperSolve(n, x, y, au, jau)
CALL OK(ALL(ABS(x - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "diagonal matrix")

END PROGRAM main

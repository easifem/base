!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Modified ILU(0) factorization

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MILU0
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 2 1 1 |
!     | 4 6 0 |
!     | 2 0 5 |
REAL(DFP) :: a(7), alu(8)
INTEGER(I4B) :: ja(7), ia(4), jlu(8), ju(3), iw(3), ierr

a = [2.0_DFP, 1.0_DFP, 1.0_DFP, 4.0_DFP, 6.0_DFP, 2.0_DFP, 5.0_DFP]
ja = [1, 2, 3, 1, 2, 1, 3]
ia = [1, 4, 6, 8]

! Test 1: the factors keep the pattern of A. The routine subtracts the fill
! from the diagonal, so L*U has the same row sums as A: 4, 10 and 7.
!   L = | 1 0 0 |   U = | 2 1 1 |
!       | 2 1 0 |       | 0 2 0 |
!       | 1 0 1 |       | 0 0 3 |
CALL MILU0(3, a, ja, ia, alu, jlu, ju, iw, ierr)
CALL OK(ierr .EQ. 0, "factors: success")
CALL OK(ALL(ABS(1.0_DFP/alu(1:3) - [2.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "factors: diagonal of U")
CALL OK(ALL(jlu(1:8) .EQ. [5, 7, 8, 9, 2, 3, 1, 1]), &
        "factors: row starts and columns")
CALL OK(ALL(ju .EQ. [5, 8, 9]), &
        "factors: row starts of U")
CALL OK(ALL(ABS(alu(5:8) - [1.0_DFP, 1.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "factors: values")

! Test 2: row 2 becomes (4, 4, 0). The pivot is 4 - 2*1 - 2*1 = 0.
a(5) = 4.0_DFP
CALL MILU0(3, a, ja, ia, alu, jlu, ju, iw, ierr)
CALL OK(ierr .EQ. 2, "zero pivot in row 2")

! Test 3: row 3 becomes (2, 5, 0), without a diagonal element
a(5) = 6.0_DFP
ja(7) = 2
CALL MILU0(3, a, ja, ia, alu, jlu, ju, iw, ierr)
CALL OK(ierr .EQ. 3, "no diagonal element in row 3")

END PROGRAM main

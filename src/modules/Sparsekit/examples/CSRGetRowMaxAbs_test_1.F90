!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the largest magnitude in each row

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetRowMaxAbs
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(6), dd(3)
INTEGER(I4B) :: ja(6), ia(4)

! The matrix is
!   | -2 5  0 |
!   |  3 4 -6 |
!   |  0 7  0 |
a = [-2.0_DFP, 5.0_DFP, 3.0_DFP, 4.0_DFP, -6.0_DFP, 7.0_DFP]
ja = [1, 2, 1, 2, 3, 2]
ia = [1, 3, 6, 7]
CALL CSRGetRowMaxAbs(3, a, ja, ia, dd)

! The result has the sign of the diagonal element
CALL OK(ABS(dd(1) + 5.0_DFP) .LT. tol, "negative diagonal element")
CALL OK(ABS(dd(2) - 6.0_DFP) .LT. tol, "positive diagonal element")
CALL OK(ABS(dd(3) - 7.0_DFP) .LT. tol, "missing diagonal element")

END PROGRAM main

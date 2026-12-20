!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Compute the bandwidths of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetBandwidth
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: bndav
INTEGER(I4B) :: ja(6), ia(4), ml, mu, iband

! Test 1: the widths of the rows are 2, 3 and 1
!   | x x 0 |
!   | x x x |
!   | 0 0 x |
ja = [1, 2, 1, 2, 3, 3]
ia = [1, 3, 6, 7]
CALL CSRGetBandwidth(3, ja, ia, ml, mu, iband, bndav)
CALL OK(ml .EQ. 1 .AND. mu .EQ. 1, "lower and upper bandwidth")
CALL OK(iband .EQ. 3, "largest width")
CALL OK(ABS(bndav - 2.0_DFP) .LT. tol, "average width")

! Test 2: all elements are above the diagonal, and row 3 is empty
!   | 0 x 0 |
!   | 0 0 x |
!   | 0 0 0 |
ja(1:2) = [2, 3]
ia = [1, 2, 3, 3]
CALL CSRGetBandwidth(3, ja, ia, ml, mu, iband, bndav)
CALL OK(ml .EQ. -1 .AND. mu .EQ. 1, "negative lower bandwidth")
CALL OK(iband .EQ. 1, "empty row: largest width")
CALL OK(ABS(bndav - 2.0_DFP/3.0_DFP) .LT. tol, "empty row: average width")

END PROGRAM main

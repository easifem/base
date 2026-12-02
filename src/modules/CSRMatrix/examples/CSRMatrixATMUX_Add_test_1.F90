!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: CSRMatrixATMUX_Add computes y = y + s A^T x from CSR arrays
!
! Description:
!   The matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   is given by its CSR arrays a, ja, ia. With x = (1, 2, 3) the
!   product is A^T x = (16, 8, 26). The product is added to y.

PROGRAM main
USE CSRMatrix_Method, ONLY: CSRMatrixATMUX_Add
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: a(6) = [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                                4.0_DFP, 5.0_DFP, 6.0_DFP]
!! nonzero values, row by row
INTEGER(I4B), PARAMETER :: ja(6) = [1, 2, 2, 3, 1, 3]
!! column index of each nonzero value
INTEGER(I4B), PARAMETER :: ia(n + 1) = [1, 3, 5, 7]
!! start of each row in a and ja
REAL(DFP), PARAMETER :: x(n) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: atx(n) = [16.0_DFP, 8.0_DFP, 26.0_DFP]
!! exact value of A^T x
REAL(DFP), PARAMETER :: y0(n) = [1.0_DFP, -1.0_DFP, 2.0_DFP]
!! value of y before the call

! Test 1: y = y + s A^T x
BLOCK
  REAL(DFP) :: y(n)
  y = y0
  CALL CSRMatrixATMUX_Add(n=n, x=x, y=y, a=a, ja=ja, ia=ia, s=-1.0_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 - atx))) .LT. tol, &
          "CSRMatrixATMUX_Add_1: y = y + s A^T x")
END BLOCK

! Test 2: s = 0 leaves y unchanged
BLOCK
  REAL(DFP) :: y(n)
  y = y0
  CALL CSRMatrixATMUX_Add(n=n, x=x, y=y, a=a, ja=ja, ia=ia, s=0.0_DFP)
  CALL OK(MAXVAL(ABS(y - y0)) .LT. tol, &
          "CSRMatrixATMUX_Add_1: s = 0 keeps y")
END BLOCK

END PROGRAM main

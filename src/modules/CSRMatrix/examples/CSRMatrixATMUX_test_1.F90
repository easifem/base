!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: CSRMatrixATMUX computes y = A^T x and y = s A^T x
!
! Description:
!   The matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   is given by its CSR arrays a, ja, ia. With x = (1, 2, 3) the
!   product is A^T x = (16, 8, 26). A 2 x 3 matrix
!
!     B = | 1 0 2 |
!         | 0 3 1 |
!
!   checks the rectangular case: n is the number of rows of B, and
!   y has one entry per column, B^T (1, 2) = (1, 6, 4).

PROGRAM main
USE CSRMatrix_Method, ONLY: CSRMatrixATMUX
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

! Test 1: y = A^T x (CSRMatrixATMUX1), old values of y are overwritten
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL CSRMatrixATMUX(n=n, x=x, y=y, a=a, ja=ja, ia=ia)
  CALL OK(MAXVAL(ABS(y - atx)) .LT. tol, "CSRMatrixATMUX1: y = A^T x")
END BLOCK

! Test 2: y = s A^T x (CSRMatrixATMUX2)
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL CSRMatrixATMUX(n=n, x=x, y=y, a=a, ja=ja, ia=ia, s=3.0_DFP)
  CALL OK(MAXVAL(ABS(y - 3.0_DFP * atx)) .LT. tol, &
          "CSRMatrixATMUX2: y = s A^T x")
END BLOCK

! Test 3: rectangular matrix, y = B^T x
BLOCK
  REAL(DFP), PARAMETER :: b(4) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP]
  INTEGER(I4B), PARAMETER :: jb(4) = [1, 3, 2, 3]
  INTEGER(I4B), PARAMETER :: ib(3) = [1, 3, 5]
  REAL(DFP) :: y(3)
  y = 100.0_DFP
  CALL CSRMatrixATMUX(n=2, x=[1.0_DFP, 2.0_DFP], y=y, a=b, ja=jb, ia=ib)
  CALL OK(MAXVAL(ABS(y - [1.0_DFP, 6.0_DFP, 4.0_DFP])) .LT. tol, &
          "CSRMatrixATMUX1: rectangular, y = B^T x")
END BLOCK

END PROGRAM main

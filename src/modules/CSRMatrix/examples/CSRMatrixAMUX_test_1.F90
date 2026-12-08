!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: CSRMatrixAMUX computes y = A x and y = s A x from CSR arrays
!
! Description:
!   The matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   is given by its CSR arrays a, ja, ia. With x = (1, 2, 3) the
!   product is A x = (5, 18, 23). The old values of y are overwritten.

PROGRAM main
USE CSRMatrix_Method, ONLY: CSRMatrixAMUX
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
REAL(DFP), PARAMETER :: ax(n) = [5.0_DFP, 18.0_DFP, 23.0_DFP]
!! exact value of A x

! Test 1: y = A x (CSRMatrixAMUX1), old values of y are overwritten
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL CSRMatrixAMUX(n=n, x=x, y=y, a=a, ja=ja, ia=ia)
  CALL OK(MAXVAL(ABS(y - ax)) .LT. tol, "CSRMatrixAMUX1: y = A x")
END BLOCK

! Test 2: y = s A x (CSRMatrixAMUX2)
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL CSRMatrixAMUX(n=n, x=x, y=y, a=a, ja=ja, ia=ia, s=-2.0_DFP)
  CALL OK(MAXVAL(ABS(y + 2.0_DFP * ax)) .LT. tol, &
          "CSRMatrixAMUX2: y = s A x")
END BLOCK

! Test 3: only the first n entries of y are written
BLOCK
  REAL(DFP) :: y(n + 1)
  y = 100.0_DFP
  CALL CSRMatrixAMUX(n=n, x=x, y=y, a=a, ja=ja, ia=ia)
  CALL OK(MAXVAL(ABS(y(1:n) - ax)) .LT. tol .AND. &
          ABS(y(n + 1) - 100.0_DFP) .LT. tol, &
          "CSRMatrixAMUX1: y(n+1:) is not changed")
END BLOCK

END PROGRAM main

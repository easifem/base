!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoZeros gives the zeros of the Lobatto polynomial

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoEval
USE LobattoPolynomialUtility, ONLY: LobattoZeros
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B) :: order

! Test 1: the polynomial of degree n is zero at all n points
DO order = 2, 8
  CALL CheckZeros(order)
END DO

! Test 2: known zeros for n = 4 are -1, -1/sqrt(5), 1/sqrt(5), 1
BLOCK
  REAL(DFP) :: z(4)
  z = LobattoZeros(n=4_I4B)
  CALL OK(MAXVAL(ABS(z - [-1.0_DFP, -1.0_DFP / SQRT(5.0_DFP), &
                          1.0_DFP / SQRT(5.0_DFP), 1.0_DFP])) .LT. tol, &
          "n=4: known zeros")
END BLOCK

! Test 3: n = 1, the zero of (1+x)/2 is -1
BLOCK
  REAL(DFP) :: z(1)
  z = LobattoZeros(n=1_I4B)
  CALL OK(ABS(LobattoEval(n=1_I4B, x=z(1))) .LT. tol, "n=1: zero")
END BLOCK

CONTAINS

SUBROUTINE CheckZeros(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: z(n)
  z = LobattoZeros(n=n)
  CALL OK(MAXVAL(ABS(LobattoEval(n=n, x=z))) .LT. tol, &
          "polynomial is zero at the points")
  CALL OK(ALL(z(2:n) .GT. z(1:n - 1)), "points are increasing")
END SUBROUTINE CheckZeros

END PROGRAM main

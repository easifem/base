!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Zeros of unscaled Lobatto polynomials of degree two to six.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEval
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoZeros
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: degree two
BLOCK
  REAL(DFP) :: z(2)
  z = UnscaledLobattoZeros(n=2_I4B)
  CALL OK(MAXVAL(ABS(z - [-1.0_DFP, 1.0_DFP])) .LT. tol, "n = 2")
END BLOCK

! Test 2: degree four
BLOCK
  REAL(DFP) :: z(4), a
  a = SQRT(1.0_DFP / 5.0_DFP)
  z = UnscaledLobattoZeros(n=4_I4B)
  CALL OK(MAXVAL(ABS(z - [-1.0_DFP, -a, a, 1.0_DFP])) .LT. tol, "n = 4")
END BLOCK

! Test 3: degree five
BLOCK
  REAL(DFP) :: z(5), a
  a = SQRT(3.0_DFP / 7.0_DFP)
  z = UnscaledLobattoZeros(n=5_I4B)
  CALL OK(MAXVAL(ABS(z - [-1.0_DFP, -a, 0.0_DFP, a, 1.0_DFP])) .LT. tol, &
          "n = 5")
END BLOCK

! Test 4: the polynomial is zero at the zeros, for degree two to six
BLOCK
  REAL(DFP) :: z(6), y(6)
  INTEGER(I4B) :: n
  REAL(DFP) :: maxError

  maxError = 0.0_DFP
  DO n = 2, 6
    z(1:n) = UnscaledLobattoZeros(n=n)
    y(1:n) = UnscaledLobattoEval(n=n, x=z(1:n))
    maxError = MAX(maxError, MAXVAL(ABS(y(1:n))))
  END DO
  CALL OK(maxError .LT. tol, "polynomial is zero at its zeros")
END BLOCK
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Evaluate all first derivatives at one point.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoGradientEval
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoGradientEvalAll
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP

! Test 1: lowest degrees have constant derivatives
BLOCK
  REAL(DFP) :: y0(1), y1(2)
  y0 = UnscaledLobattoGradientEvalAll(n=0_I4B, x=x)
  CALL OK(ABS(y0(1) + 0.5_DFP) .LT. tol, "n = 0")

  y1 = UnscaledLobattoGradientEvalAll(n=1_I4B, x=x)
  CALL OK(ABS(y1(1) + 0.5_DFP) .LT. tol .AND. &
          ABS(y1(2) - 0.5_DFP) .LT. tol, "n = 1")
END BLOCK

! Test 2: interior derivatives are Legendre polynomials
BLOCK
  REAL(DFP) :: y(5), expected(5)
  expected(1) = -0.5_DFP
  expected(2) = 0.5_DFP
  expected(3) = x
  expected(4) = 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)
  expected(5) = 0.5_DFP * (5.0_DFP * x**3 - 3.0_DFP * x)

  y = UnscaledLobattoGradientEvalAll(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, "n = 4, analytic formulas")
END BLOCK

! Test 3: each entry agrees with UnscaledLobattoGradientEval
BLOCK
  REAL(DFP) :: y(7), expected(7)
  INTEGER(I4B) :: ii

  y = UnscaledLobattoGradientEvalAll(n=6_I4B, x=x)
  DO ii = 0, 6
    expected(ii + 1) = UnscaledLobattoGradientEval(n=ii, x=x)
  END DO
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, &
          "n = 6, same as UnscaledLobattoGradientEval")
END BLOCK
END PROGRAM main

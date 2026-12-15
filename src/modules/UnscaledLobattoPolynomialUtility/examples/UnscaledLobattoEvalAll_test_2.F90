!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Evaluate all unscaled Lobatto polynomials at one point.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEval
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEvalAll
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP

! Test 1: n = 0 gives only the first endpoint function
BLOCK
  REAL(DFP) :: y(1)
  y = UnscaledLobattoEvalAll(n=0_I4B, x=x)
  CALL OK(ABS(y(1) - 0.5_DFP * (1.0_DFP - x)) .LT. tol, "n = 0")
END BLOCK

! Test 2: n = 1 gives the two endpoint functions
BLOCK
  REAL(DFP) :: y(2)
  y = UnscaledLobattoEvalAll(n=1_I4B, x=x)
  CALL OK(ABS(y(1) - 0.5_DFP * (1.0_DFP - x)) .LT. tol, &
          "n = 1, first endpoint function")
  CALL OK(ABS(y(2) - 0.5_DFP * (1.0_DFP + x)) .LT. tol, &
          "n = 1, second endpoint function")
END BLOCK

! Test 3: n = 4 agrees with the analytic formulas
BLOCK
  REAL(DFP) :: y(5), expected(5)
  expected(1) = 0.5_DFP * (1.0_DFP - x)
  expected(2) = 0.5_DFP * (1.0_DFP + x)
  expected(3) = 0.5_DFP * (x**2 - 1.0_DFP)
  expected(4) = 0.5_DFP * (x**3 - x)
  expected(5) = (5.0_DFP * x**4 - 6.0_DFP * x**2 + 1.0_DFP) / 8.0_DFP

  y = UnscaledLobattoEvalAll(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, "n = 4, analytic formulas")
END BLOCK

! Test 4: interior functions are zero at the end points
BLOCK
  REAL(DFP) :: y(7)
  y = UnscaledLobattoEvalAll(n=6_I4B, x=-1.0_DFP)
  CALL OK(ABS(y(1) - 1.0_DFP) .LT. tol .AND. &
          MAXVAL(ABS(y(2:7))) .LT. tol, "x = -1")

  y = UnscaledLobattoEvalAll(n=6_I4B, x=1.0_DFP)
  CALL OK(ABS(y(2) - 1.0_DFP) .LT. tol .AND. ABS(y(1)) .LT. tol .AND. &
          MAXVAL(ABS(y(3:7))) .LT. tol, "x = 1")
END BLOCK

! Test 5: each entry agrees with UnscaledLobattoEval
BLOCK
  REAL(DFP) :: y(7), expected(7)
  INTEGER(I4B) :: ii

  y = UnscaledLobattoEvalAll(n=6_I4B, x=x)
  DO ii = 0, 6
    expected(ii + 1) = UnscaledLobattoEval(n=ii, x=x)
  END DO
  CALL OK(MAXVAL(ABS(y - expected)) .LT. tol, &
          "n = 6, same as UnscaledLobattoEval")
END BLOCK
END PROGRAM main

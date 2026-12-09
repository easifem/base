!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoLaplacianEval against analytic second derivatives

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoLaplacianEval
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: degrees 0 and 1 are linear
BLOCK
  REAL(DFP) :: y(3)
  y = UnscaledLobattoLaplacianEval(n=0_I4B, x=x)
  CALL OK(MAXVAL(ABS(y)) .LT. tol, "degree 0")
  y = UnscaledLobattoLaplacianEval(n=1_I4B, x=x)
  CALL OK(MAXVAL(ABS(y)) .LT. tol, "degree 1")
END BLOCK

! Test 2: the second derivative of degree n is P'(n-1)
BLOCK
  REAL(DFP) :: y(3)
  y = UnscaledLobattoLaplacianEval(n=2_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - 1.0_DFP)) .LT. tol, "degree 2")
  y = UnscaledLobattoLaplacianEval(n=3_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - 3.0_DFP * x)) .LT. tol, "degree 3")
  y = UnscaledLobattoLaplacianEval(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - (7.5_DFP * x**2 - 1.5_DFP))) .LT. tol, &
          "degree 4")
END BLOCK

! Test 3: one point
CALL OK(ABS(UnscaledLobattoLaplacianEval(n=3_I4B, x=0.5_DFP) &
            - 1.5_DFP) .LT. tol, "degree 3 at one point")
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalEval for lambda=1 and for edge degrees

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEval
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP) :: theta(3), x(3)

theta = [0.3_DFP, 1.1_DFP, 2.5_DFP]
x = COS(theta)

! Test 1: lambda=1 gives U_n(COS(theta)) = SIN((n+1)*theta)/SIN(theta)
BLOCK
  REAL(DFP) :: y(3)
  y = UltrasphericalEval(n=5_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(y - SIN(6.0_DFP * theta) / SIN(theta))) .LT. tol, &
          "vector: Chebyshev polynomial of second kind, n=5")
END BLOCK

! Test 2: scalar and vector agree
BLOCK
  REAL(DFP) :: y(3), ys
  INTEGER(I4B) :: n
  DO n = 0, 6
    y = UltrasphericalEval(n=n, lambda=lambda, x=x)
    ys = UltrasphericalEval(n=n, lambda=lambda, x=x(2))
    CALL OK(ABS(y(2) - ys) .LT. tol, "scalar and vector agree")
  END DO
END BLOCK

! Test 3: degrees zero and one
BLOCK
  REAL(DFP) :: y(3)
  y = UltrasphericalEval(n=0_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(y - 1.0_DFP)) .LT. tol, "n=0 gives one")
  y = UltrasphericalEval(n=1_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(y - 2.0_DFP * x)) .LT. tol, "n=1 gives 2*lambda*x")
END BLOCK

! Test 4: negative degree gives zero
BLOCK
  REAL(DFP) :: y(3), ys
  y = UltrasphericalEval(n=-1_I4B, lambda=lambda, x=x)
  ys = UltrasphericalEval(n=-1_I4B, lambda=lambda, x=x(1))
  CALL OK(MAXVAL(ABS(y)) .LT. tol, "vector: negative n gives zero")
  CALL OK(ABS(ys) .LT. tol, "scalar: negative n gives zero")
END BLOCK
END PROGRAM main

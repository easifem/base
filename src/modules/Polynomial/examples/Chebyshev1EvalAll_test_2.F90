!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1EvalAll at one point

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalAll
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP

! Test 1: every degree agrees with cos(n * acos(x))
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: ans(6), expected(6)
  ans = Chebyshev1EvalAll(n=5_I4B, x=x)
  expected = [(COS(REAL(ii, DFP) * ACOS(x)), ii=0, 5)]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "degrees 0 to 5")
END BLOCK

! Test 2: smallest degrees
BLOCK
  REAL(DFP) :: ans0(1), ans1(2)
  ans0 = Chebyshev1EvalAll(n=0_I4B, x=x)
  ans1 = Chebyshev1EvalAll(n=1_I4B, x=x)
  CALL OK(ABS(ans0(1) - 1.0_DFP) .LT. tol, "n=0 gives one")
  CALL OK(MAXVAL(ABS(ans1 - [1.0_DFP, x])) .LT. tol, "n=1 gives 1 and x")
END BLOCK
END PROGRAM main

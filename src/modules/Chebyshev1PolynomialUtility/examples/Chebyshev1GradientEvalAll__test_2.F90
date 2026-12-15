!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1GradientEvalAll_ at one point

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEvalAll_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP

! Test 1: the first n+1 entries are set, the rest is left alone
BLOCK
  REAL(DFP) :: ans(6)
  INTEGER(I4B) :: tsize
  ans = mark
  CALL Chebyshev1GradientEvalAll_(n=3_I4B, x=x, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(ABS(ans(4) - (12.0_DFP * x**2 - 3.0_DFP)) .LT. tol, &
          "entry 4 is the derivative of degree three")
  CALL OK(ALL(ans(5:) .EQ. mark), "unused entries are untouched")
END BLOCK

! Test 2: a negative degree writes nothing
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize
  ans = mark
  CALL Chebyshev1GradientEvalAll_(n=-1_I4B, x=x, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "tsize is zero for n=-1")
  CALL OK(ALL(ans .EQ. mark), "ans is untouched for n=-1")
END BLOCK
END PROGRAM main

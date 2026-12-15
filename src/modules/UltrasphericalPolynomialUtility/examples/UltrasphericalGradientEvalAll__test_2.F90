!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalGradientEvalAll_ in larger arrays

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalGradientEvalAll_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: marker = -99.0_DFP

! Test 1: single point, entries after tsize are not touched
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: ans(6), expected(4)
  INTEGER(I4B) :: tsize
  expected = [0.0_DFP, 2.0_DFP, 8.0_DFP * x, 24.0_DFP * x**2 - 4.0_DFP]
  ans = marker
  CALL UltrasphericalGradientEvalAll_(n=3_I4B, lambda=lambda, x=x, &
                                      ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(1:4) - expected)) .LT. tol, "scalar x, n=3")
  CALL OK(ALL(ABS(ans(5:6) - marker) .LT. tol), &
          "entries after tsize are unchanged")
END BLOCK

! Test 2: single point, edge degrees
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize
  CALL UltrasphericalGradientEvalAll_(n=0_I4B, lambda=lambda, &
                                      x=0.3_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1, "tsize is one for n=0")
  CALL OK(ABS(ans(1)) .LT. tol, "derivative of degree zero is zero")
  CALL UltrasphericalGradientEvalAll_(n=-1_I4B, lambda=lambda, &
                                      x=0.3_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "tsize is zero for negative n")
END BLOCK

! Test 3: many points in a larger array
BLOCK
  REAL(DFP) :: x(3), ans(5, 6)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]
  ans = marker
  CALL UltrasphericalGradientEvalAll_(n=3_I4B, lambda=lambda, x=x, &
                                      ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "active sizes")
  CALL OK(MAXVAL(ABS(ans(1:3, 4) - 24.0_DFP * x**2 + 4.0_DFP)) &
          .LT. tol, "derivative of degree three")
  CALL OK(ALL(ABS(ans(4:5, :) - marker) .LT. tol), &
          "rows after nrow are unchanged")
  CALL OK(ALL(ABS(ans(:, 5:6) - marker) .LT. tol), &
          "columns after ncol are unchanged")
END BLOCK
END PROGRAM main

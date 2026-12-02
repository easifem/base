!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreGradientEvalAll at one point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: derivatives of P0, P1, P2 and P3 at one point
BLOCK
  REAL(DFP) :: x, ans(4), expected(4)

  x = 0.3_DFP
  ans = LegendreGradientEvalAll(n=3_I4B, x=x)

  expected(1) = 0.0_DFP
  expected(2) = 1.0_DFP
  expected(3) = 3.0_DFP * x
  expected(4) = 0.5_DFP * (15.0_DFP * x**2 - 3.0_DFP)

  CALL OK(ALL(ABS(ans - expected) .LT. tol), "dP0 to dP3 at x=0.3")
END BLOCK

! Test 2: end point, dPn(1) = n * (n+1) / 2
BLOCK
  REAL(DFP) :: ans(6), expected(6)
  INTEGER(I4B) :: ii

  ans = LegendreGradientEvalAll(n=5_I4B, x=1.0_DFP)
  DO ii = 0, 5
    expected(ii + 1) = 0.5_DFP * REAL(ii * (ii + 1), KIND=DFP)
  END DO
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "dPn(1) = n*(n+1)/2")
END BLOCK

! Test 3: smallest orders
BLOCK
  REAL(DFP) :: ans0(1), ans1(2)

  ans0 = LegendreGradientEvalAll(n=0_I4B, x=0.3_DFP)
  CALL OK(ABS(ans0(1)) .LT. tol, "n=0 returns dP0")

  ans1 = LegendreGradientEvalAll(n=1_I4B, x=0.3_DFP)
  CALL OK(ALL(ABS(ans1 - [0.0_DFP, 1.0_DFP]) .LT. tol), &
          "n=1 returns dP0 and dP1")
END BLOCK

! Test 4: one point and many points agree
BLOCK
  REAL(DFP) :: x(3), ans(3, 5), row(5)
  INTEGER(I4B) :: ii
  LOGICAL :: isok

  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  ans = LegendreGradientEvalAll(n=4_I4B, x=x)

  isok = .TRUE.
  DO ii = 1, 3
    row = LegendreGradientEvalAll(n=4_I4B, x=x(ii))
    isok = isok .AND. ALL(ABS(ans(ii, :) - row) .LT. tol)
  END DO
  CALL OK(isok, "rows of vector call equal scalar calls")
END BLOCK

END PROGRAM main

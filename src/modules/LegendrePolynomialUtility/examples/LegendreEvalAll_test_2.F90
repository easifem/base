!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreEvalAll at one point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: values of P0, P1, P2 and P3 at one point
BLOCK
  REAL(DFP) :: x, ans(4), expected(4)

  x = 0.3_DFP
  ans = LegendreEvalAll(n=3_I4B, x=x)

  expected(1) = 1.0_DFP
  expected(2) = x
  expected(3) = 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)
  expected(4) = 0.5_DFP * (5.0_DFP * x**3 - 3.0_DFP * x)

  CALL OK(ALL(ABS(ans - expected) .LT. tol), "P0 to P3 at x=0.3")
END BLOCK

! Test 2: end points, Pn(1) = 1 and Pn(-1) = (-1)**n
BLOCK
  REAL(DFP) :: ans(6), sgn(6)

  sgn = [1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP]

  ans = LegendreEvalAll(n=5_I4B, x=1.0_DFP)
  CALL OK(ALL(ABS(ans - 1.0_DFP) .LT. tol), "Pn(1) = 1")

  ans = LegendreEvalAll(n=5_I4B, x=-1.0_DFP)
  CALL OK(ALL(ABS(ans - sgn) .LT. tol), "Pn(-1) = (-1)**n")
END BLOCK

! Test 3: smallest orders
BLOCK
  REAL(DFP) :: ans0(1), ans1(2)

  ans0 = LegendreEvalAll(n=0_I4B, x=0.3_DFP)
  CALL OK(ABS(ans0(1) - 1.0_DFP) .LT. tol, "n=0 returns P0")

  ans1 = LegendreEvalAll(n=1_I4B, x=0.3_DFP)
  CALL OK(ALL(ABS(ans1 - [1.0_DFP, 0.3_DFP]) .LT. tol), &
          "n=1 returns P0 and P1")
END BLOCK

! Test 4: one point and many points agree
BLOCK
  REAL(DFP) :: x(3), ans(3, 5), row(5)
  INTEGER(I4B) :: ii
  LOGICAL :: isok

  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  ans = LegendreEvalAll(n=4_I4B, x=x)

  isok = .TRUE.
  DO ii = 1, 3
    row = LegendreEvalAll(n=4_I4B, x=x(ii))
    isok = isok .AND. ALL(ABS(ans(ii, :) - row) .LT. tol)
  END DO
  CALL OK(isok, "rows of vector call equal scalar calls")
END BLOCK

END PROGRAM main

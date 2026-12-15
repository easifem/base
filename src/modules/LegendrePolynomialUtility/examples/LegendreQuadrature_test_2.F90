!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreQuadrature for all rules and for onlyInside

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: the rules are exact up to their degree
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: pt(n), wt(n)

  CALL LegendreQuadrature(n=n, pt=pt, wt=wt, quadType=qp%Gauss)
  CALL OK(IsExact(pt, wt, 2_I4B * n - 1_I4B), "Gauss, degree 2n-1")

  CALL LegendreQuadrature(n=n, pt=pt, wt=wt, quadType=qp%GaussRadau)
  CALL OK(IsExact(pt, wt, 2_I4B * n - 2_I4B), "GaussRadau, degree 2n-2")

  CALL LegendreQuadrature(n=n, pt=pt, wt=wt, quadType=qp%GaussRadauLeft)
  CALL OK(IsExact(pt, wt, 2_I4B * n - 2_I4B), "GaussRadauLeft, degree 2n-2")

  CALL LegendreQuadrature(n=n, pt=pt, wt=wt, quadType=qp%GaussRadauRight)
  CALL OK(IsExact(pt, wt, 2_I4B * n - 2_I4B), &
          "GaussRadauRight, degree 2n-2")

  CALL LegendreQuadrature(n=n, pt=pt, wt=wt, quadType=qp%GaussLobatto)
  CALL OK(IsExact(pt, wt, 2_I4B * n - 3_I4B), "GaussLobatto, degree 2n-3")
END BLOCK

! Test 2: known points and weights
BLOCK
  REAL(DFP) :: pt(2), wt(2)
  REAL(DFP), PARAMETER :: one = 1.0_DFP, third = 1.0_DFP / 3.0_DFP
  REAL(DFP), PARAMETER :: half = 0.5_DFP, onehalf = 1.5_DFP

  CALL LegendreQuadrature(n=2_I4B, pt=pt, wt=wt, quadType=qp%GaussRadauLeft)
  CALL OK(ALL(ABS(pt - [-one, third]) .LT. tol), "GaussRadauLeft points")
  CALL OK(ALL(ABS(wt - [half, onehalf]) .LT. tol), "GaussRadauLeft weights")

  CALL LegendreQuadrature(n=2_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussRadauRight)
  CALL OK(ALL(ABS(pt - [-third, one]) .LT. tol), "GaussRadauRight points")
  CALL OK(ALL(ABS(wt - [onehalf, half]) .LT. tol), &
          "GaussRadauRight weights")

  CALL LegendreQuadrature(n=2_I4B, pt=pt, wt=wt, quadType=qp%GaussLobatto)
  CALL OK(ALL(ABS(pt - [-one, one]) .LT. tol), "GaussLobatto points")
  CALL OK(ALL(ABS(wt - one) .LT. tol), "GaussLobatto weights")
END BLOCK

! Test 3: one point Gauss rule
BLOCK
  REAL(DFP) :: pt(1), wt(1)

  CALL LegendreQuadrature(n=1_I4B, pt=pt, wt=wt, quadType=qp%Gauss)
  CALL OK(ABS(pt(1)) .LT. tol, "point of one point Gauss rule")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "weight of one point Gauss rule")
END BLOCK

! Test 4: the weights are optional
BLOCK
  REAL(DFP) :: pt(4), wt(4), pt0(4)

  CALL LegendreQuadrature(n=4_I4B, pt=pt, wt=wt, quadType=qp%GaussLobatto)
  CALL LegendreQuadrature(n=4_I4B, pt=pt0, quadType=qp%GaussLobatto)
  CALL OK(ALL(ABS(pt - pt0) .LT. tol), "same points without weights")
END BLOCK

! Test 5: onlyInside returns n points, without the end points
BLOCK
  REAL(DFP) :: pt(3), wt(3), pt4(4), wt4(4), pt5(5), wt5(5)

  CALL LegendreQuadrature(n=4_I4B, pt=pt4, wt=wt4, &
                          quadType=qp%GaussRadauLeft)
  CALL LegendreQuadrature(n=3_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussRadauLeft, onlyInside=math%yes)
  CALL OK(ALL(ABS(pt - pt4(2:4)) .LT. tol) .AND. &
          ALL(ABS(wt - wt4(2:4)) .LT. tol), &
          "GaussRadauLeft without left end point")

  CALL LegendreQuadrature(n=4_I4B, pt=pt4, wt=wt4, &
                          quadType=qp%GaussRadauRight)
  CALL LegendreQuadrature(n=3_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussRadauRight, onlyInside=math%yes)
  CALL OK(ALL(ABS(pt - pt4(1:3)) .LT. tol) .AND. &
          ALL(ABS(wt - wt4(1:3)) .LT. tol), &
          "GaussRadauRight without right end point")

  CALL LegendreQuadrature(n=5_I4B, pt=pt5, wt=wt5, quadType=qp%GaussLobatto)
  CALL LegendreQuadrature(n=3_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussLobatto, onlyInside=math%yes)
  CALL OK(ALL(ABS(pt - pt5(2:4)) .LT. tol) .AND. &
          ALL(ABS(wt - wt5(2:4)) .LT. tol), &
          "GaussLobatto without both end points")
END BLOCK

CONTAINS

! Returns true if the rule integrates x**k exactly for k = 0 to degree
PURE FUNCTION IsExact(pt, wt, degree) RESULT(ans)
  REAL(DFP), INTENT(IN) :: pt(:), wt(:)
  INTEGER(I4B), INTENT(IN) :: degree
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: k
  REAL(DFP) :: expected

  ans = math%yes
  DO k = 0, degree
    expected = 0.0_DFP
    IF (MOD(k, 2_I4B) .EQ. 0) expected = 2.0_DFP / REAL(k + 1, KIND=DFP)
    ans = ans .AND. ABS(SUM(wt * pt**k) - expected) .LT. tol
  END DO
END FUNCTION IsExact

END PROGRAM main

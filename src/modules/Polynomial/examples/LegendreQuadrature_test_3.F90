!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing LegendreQuadrature for the one point Radau rules
!          and the one point Lobatto rule (an error)

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: one point Radau rule at the left end point
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL LegendreQuadrature(n=1_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussRadauLeft)
  CALL OK(ABS(pt(1) + 1.0_DFP) .LT. tol, "GaussRadauLeft, point is -1")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "GaussRadauLeft, weight is 2")
END BLOCK

! Test 2: one point Radau rule at the right end point
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL LegendreQuadrature(n=1_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussRadauRight)
  CALL OK(ABS(pt(1) - 1.0_DFP) .LT. tol, "GaussRadauRight, point is 1")
  CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "GaussRadauRight, weight is 2")
END BLOCK

! Test 3: a one point Lobatto rule does not exist
! The routine prints an error and returns zero points and weights.
BLOCK
  REAL(DFP) :: pt(1), wt(1)
  CALL LegendreQuadrature(n=1_I4B, pt=pt, wt=wt, quadType=qp%GaussLobatto)
  CALL OK(pt(1) .EQ. 0.0_DFP .AND. wt(1) .EQ. 0.0_DFP, &
          "GaussLobatto, n=1 gives zero point and weight")
END BLOCK

END PROGRAM main

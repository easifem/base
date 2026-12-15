!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LegendreQuadrature with GaussLegendre names and an
!          unsupported quadType

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: n = 4

! Test 1: each GaussLegendre name gives the rule of its short name
CALL CheckAlias(qp%Gauss, qp%GaussLegendre, "GaussLegendre")
CALL CheckAlias(qp%GaussRadau, qp%GaussLegendreRadau, &
                "GaussLegendreRadau")
CALL CheckAlias(qp%GaussRadauLeft, qp%GaussLegendreRadauLeft, &
                "GaussLegendreRadauLeft")
CALL CheckAlias(qp%GaussRadauRight, qp%GaussLegendreRadauRight, &
                "GaussLegendreRadauRight")
CALL CheckAlias(qp%GaussLobatto, qp%GaussLegendreLobatto, &
                "GaussLegendreLobatto")

! Test 2: an unsupported quadType prints an error and gives zeros
BLOCK
  REAL(DFP) :: pt(n), wt(n)
  pt = 99.0_DFP
  wt = 99.0_DFP
  CALL LegendreQuadrature(n=n, pt=pt, wt=wt, quadType=qp%GaussChebyshev)
  CALL OK(ALL(pt .EQ. 0.0_DFP) .AND. ALL(wt .EQ. 0.0_DFP), &
          "unsupported quadType, zeros")
END BLOCK

CONTAINS

SUBROUTINE CheckAlias(quadType, alias, label)
  INTEGER(I4B), INTENT(IN) :: quadType
  INTEGER(I4B), INTENT(IN) :: alias
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP) :: pt1(n), wt1(n), pt2(n), wt2(n)
  CALL LegendreQuadrature(n=n, pt=pt1, wt=wt1, quadType=quadType)
  pt2 = 99.0_DFP
  wt2 = 99.0_DFP
  CALL LegendreQuadrature(n=n, pt=pt2, wt=wt2, quadType=alias)
  CALL OK(MAXVAL(ABS(pt1 - pt2)) .LT. tol .AND. &
          MAXVAL(ABS(wt1 - wt2)) .LT. tol, label)
END SUBROUTINE CheckAlias

END PROGRAM main

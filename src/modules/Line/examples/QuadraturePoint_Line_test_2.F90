!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: The generic names Gauss, GaussRadau, GaussRadauLeft,
! GaussRadauRight and GaussLobatto give the Legendre rules.
!
! A Radau rule without a side, such as GaussRadau or GaussLegendreRadau,
! gives the left Radau rule.

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: order = 5

! Test 1: Gauss is GaussLegendre
CALL Check(qpopt%Gauss, qpopt%GaussLegendre, "Gauss")

! Test 2: GaussRadau is GaussLegendreRadauLeft
CALL Check(qpopt%GaussRadau, qpopt%GaussLegendreRadauLeft, "GaussRadau")

! Test 3: GaussRadauLeft is GaussLegendreRadauLeft
CALL Check(qpopt%GaussRadauLeft, qpopt%GaussLegendreRadauLeft, &
           "GaussRadauLeft")

! Test 4: GaussRadauRight is GaussLegendreRadauRight
CALL Check(qpopt%GaussRadauRight, qpopt%GaussLegendreRadauRight, &
           "GaussRadauRight")

! Test 5: GaussLobatto is GaussLegendreLobatto
CALL Check(qpopt%GaussLobatto, qpopt%GaussLegendreLobatto, "GaussLobatto")

! Test 6: GaussLegendreRadau is GaussLegendreRadauLeft
CALL Check(qpopt%GaussLegendreRadau, qpopt%GaussLegendreRadauLeft, &
           "GaussLegendreRadau")

CONTAINS

SUBROUTINE Check(generic, legendre, aname)
  INTEGER(I4B), INTENT(IN) :: generic
  !! generic quadrature type
  INTEGER(I4B), INTENT(IN) :: legendre
  !! matching Legendre quadrature type
  CHARACTER(*), INTENT(IN) :: aname
  !! name of the generic type, for the messages

  REAL(DFP), ALLOCATABLE :: a(:, :), b(:, :)
  LOGICAL(LGT) :: isok

  a = QuadraturePoint_Line(order=order, quadType=generic, &
                           layout="INCREASING")
  b = QuadraturePoint_Line(order=order, quadType=legendre, &
                           layout="INCREASING")

  isok = ALL(SHAPE(a) .EQ. SHAPE(b))
  CALL OK(isok, aname//": same shape as the Legendre rule")
  IF (.NOT. isok) RETURN

  CALL OK(MAXVAL(ABS(a - b)) < tol, aname//": same points and weights")
  CALL OK(ABS(SUM(a(2, :)) - 2.0_DFP) < tol, aname//": weights sum to 2")
END SUBROUTINE Check

END PROGRAM main

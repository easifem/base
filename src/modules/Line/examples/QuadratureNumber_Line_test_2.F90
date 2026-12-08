!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Number of quadrature points for the generic names Gauss,
! GaussRadau and GaussLobatto, and for Radau rules without a side.

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Gauss needs 1 + order/2 points, as GaussLegendre
BLOCK
  CALL OK(QuadratureNumber_Line(3_I4B, qpopt%Gauss) == 2, &
          "Gauss, order 3: 2 points")
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%Gauss) == 3, &
          "Gauss, order 4: 3 points")
END BLOCK

! Test 2: the generic Radau rules need 2 + (order-1)/2 points
BLOCK
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussRadau) == 3, &
          "GaussRadau, order 4: 3 points")
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussRadauLeft) == 3, &
          "GaussRadauLeft, order 4: 3 points")
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussRadauRight) == 3, &
          "GaussRadauRight, order 4: 3 points")
END BLOCK

! Test 3: Radau rules without a side need 2 + (order-1)/2 points
BLOCK
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussLegendreRadau) == 3, &
          "GaussLegendreRadau, order 4: 3 points")
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussChebyshevRadau) == 3, &
          "GaussChebyshevRadau, order 4: 3 points")
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussJacobiRadau) == 3, &
          "GaussJacobiRadau, order 4: 3 points")
  CALL OK(QuadratureNumber_Line(4_I4B, qpopt%GaussUltrasphericalRadau) &
          == 3, "GaussUltrasphericalRadau, order 4: 3 points")
END BLOCK

! Test 4: GaussLobatto needs 2 + order/2 points
BLOCK
  CALL OK(QuadratureNumber_Line(3_I4B, qpopt%GaussLobatto) == 3, &
          "GaussLobatto, order 3: 3 points")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing QuadraturePoint_Quadrangle for quadrangles that are not
! parallelograms, in 2D and 3D

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendreQP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: QuadraturePoint_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: trapezoid (0,0), (2,0), (1,1), (0,1)
BLOCK
  REAL(DFP), ALLOCATABLE :: qp(:, :)
  REAL(DFP) :: xij(2, 4)

  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP]
  xij(:, 3) = [1.0_DFP, 1.0_DFP]
  xij(:, 4) = [0.0_DFP, 1.0_DFP]

  qp = QuadraturePoint_Quadrangle(order=4_I4B, quadType=GaussLegendreQP, &
                                  refQuadrangle="BIUNIT", xij=xij)
  CALL OK(ABS(SUM(qp(3, :)) - 1.5_DFP) .LT. tol, &
          "trapezoid: weights sum to the area")
  CALL OK(ABS(SUM(qp(3, :) * qp(2, :)) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "trapezoid: integral of y is 2/3")
  CALL OK(ABS(SUM(qp(3, :) * qp(1, :)**2) - 1.25_DFP) .LT. tol, &
          "trapezoid: integral of x^2 is 5/4")
END BLOCK

! Test 2: the same trapezoid with clockwise vertices
BLOCK
  REAL(DFP), ALLOCATABLE :: qp(:, :)
  REAL(DFP) :: xij(2, 4)

  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [0.0_DFP, 1.0_DFP]
  xij(:, 3) = [1.0_DFP, 1.0_DFP]
  xij(:, 4) = [2.0_DFP, 0.0_DFP]

  qp = QuadraturePoint_Quadrangle(nips=[3_I4B], quadType=GaussLegendreQP, &
                                  refQuadrangle="BIUNIT", xij=xij)
  CALL OK(MINVAL(qp(3, :)) .GT. 0.0_DFP, "clockwise: positive weights")
  CALL OK(ABS(SUM(qp(3, :) * qp(1, :)) - 7.0_DFP / 6.0_DFP) .LT. tol, &
          "clockwise: integral of x is 7/6")
END BLOCK

! Test 3: the same trapezoid in the plane z = x, areas grow by sqrt(2)
BLOCK
  REAL(DFP), ALLOCATABLE :: qp(:, :)
  REAL(DFP) :: xij(3, 4)

  xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP, 2.0_DFP]
  xij(:, 3) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]

  qp = QuadraturePoint_Quadrangle(order=4_I4B, quadType=GaussLegendreQP, &
                                  refQuadrangle="BIUNIT", xij=xij)
  CALL OK(SIZE(qp, 1) .EQ. 4, "3D: four rows (x, y, z, weight)")
  CALL OK(ABS(SUM(qp(4, :)) - 1.5_DFP * SQRT(2.0_DFP)) .LT. tol, &
          "3D: weights sum to the area")
  CALL OK(ABS(SUM(qp(4, :) * qp(3, :)) - SQRT(2.0_DFP) * 7.0_DFP / 6.0_DFP) &
          .LT. tol, "3D: integral of z is 7 sqrt(2) / 6")
END BLOCK

! Test 4: concave quadrangle (0,0), (2,0), (1/2,1/2), (0,2), area 1
BLOCK
  REAL(DFP), ALLOCATABLE :: qp(:, :)
  REAL(DFP) :: xij(2, 4)

  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP]
  xij(:, 3) = [0.5_DFP, 0.5_DFP]
  xij(:, 4) = [0.0_DFP, 2.0_DFP]

  qp = QuadraturePoint_Quadrangle(order=4_I4B, quadType=GaussLegendreQP, &
                                  refQuadrangle="BIUNIT", xij=xij)
  CALL OK(ABS(SUM(qp(3, :)) - 1.0_DFP) .LT. tol, &
          "concave: weights sum to the area")
  CALL OK(ABS(SUM(qp(3, :) * qp(1, :)) - 0.5_DFP) .LT. tol, &
          "concave: integral of x is 1/2")
END BLOCK

END PROGRAM main

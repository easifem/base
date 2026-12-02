!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetQuadraturePoints for one point and for all points

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadraturePoint_) :: obj
REAL(DFP) :: pts(3, 2)

! two points in 2D, the last row holds the weights
pts(:, 1) = [0.1_DFP, 0.2_DFP, 0.5_DFP]
pts(:, 2) = [0.3_DFP, 0.4_DFP, 1.5_DFP]
CALL Initiate(obj=obj, points=pts)

! Test 1: one point, unused coordinates are zero
BLOCK
  REAL(DFP) :: points(3), weights

  points = 99.0_DFP
  CALL GetQuadraturePoints(obj=obj, points=points, weights=weights, &
                           num=2_I4B)

  CALL OK(ALL(ABS(points - [0.3_DFP, 0.4_DFP, 0.0_DFP]) .LT. tol), &
          "GetQuadraturePoints1: coordinates, zeta is zero")
  CALL OK(ABS(weights - 1.5_DFP) .LT. tol, "GetQuadraturePoints1: weight")
END BLOCK

! Test 2: all points, points has three rows
BLOCK
  REAL(DFP), ALLOCATABLE :: points(:, :), weights(:)

  CALL GetQuadraturePoints(obj=obj, points=points, weights=weights)

  CALL OK(ALL(SHAPE(points) .EQ. [3, 2]), &
          "GetQuadraturePoints2: points shape is (3, n)")
  CALL OK(ALL(ABS(points(1:2, :) - pts(1:2, :)) .LT. tol), &
          "GetQuadraturePoints2: coordinates")
  CALL OK(ALL(points(3, :) .EQ. 0.0_DFP), &
          "GetQuadraturePoints2: zeta is zero")
  CALL OK(ALL(ABS(weights - pts(3, :)) .LT. tol), &
          "GetQuadraturePoints2: weights")
END BLOCK

END PROGRAM main

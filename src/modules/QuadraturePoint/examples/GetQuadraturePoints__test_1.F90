!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetQuadraturePoints_ which writes into given arrays

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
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

! Test 1: arrays larger than needed
BLOCK
  REAL(DFP) :: points(3, 5), weights(5)
  INTEGER(I4B) :: nrow, ncol

  points = 99.0_DFP
  weights = 99.0_DFP
  CALL GetQuadraturePoints_(obj=obj, points=points, weights=weights, &
                            nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 3_I4B, "GetQuadraturePoints1_: nrow is 3")
  CALL OK(ncol .EQ. 2_I4B, "GetQuadraturePoints1_: ncol")
  CALL OK(ALL(ABS(points(1:2, 1:ncol) - pts(1:2, :)) .LT. tol), &
          "GetQuadraturePoints1_: coordinates")
  CALL OK(ALL(ABS(weights(1:ncol) - pts(3, :)) .LT. tol), &
          "GetQuadraturePoints1_: weights")
  ! points(:, j) is [xi, eta, zeta], so zeta must be zero in 2D
  CALL OK(ALL(points(3, 1:ncol) .EQ. 0.0_DFP), &
          "GetQuadraturePoints1_: zeta is zero")
END BLOCK

END PROGRAM main

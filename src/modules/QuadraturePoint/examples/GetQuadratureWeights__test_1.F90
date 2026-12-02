!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetQuadratureWeights_ which writes into a given array

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadraturePoint_) :: obj
REAL(DFP) :: pts(2, 3)

! three points on a line, the last row holds the weights
pts(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
pts(2, :) = [0.5_DFP, 1.0_DFP, 0.5_DFP]
CALL Initiate(obj=obj, points=pts)

! Test 1: weights array larger than needed
BLOCK
  REAL(DFP) :: weights(5)
  INTEGER(I4B) :: tsize

  weights = 99.0_DFP
  CALL GetQuadratureWeights_(obj=obj, weights=weights, tsize=tsize)

  CALL OK(tsize .EQ. 3_I4B, "GetQuadratureWeights1_: tsize")
  CALL OK(ALL(ABS(weights(1:tsize) - pts(2, :)) .LT. tol), &
          "GetQuadratureWeights1_: weights")
  CALL OK(ALL(weights(tsize + 1:) .EQ. 99.0_DFP), &
          "GetQuadratureWeights1_: rest is not touched")
END BLOCK

END PROGRAM main

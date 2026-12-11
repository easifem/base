!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that GetQuadraturePoints_ sets unused rows to zero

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
REAL(DFP) :: pts(2, 2), points(4, 3), weights(3)
INTEGER(I4B) :: nrow, ncol

! two points in 1D, the last row holds the weights
pts(:, 1) = [0.1_DFP, 0.5_DFP]
pts(:, 2) = [0.3_DFP, 1.5_DFP]
CALL Initiate(obj=obj, points=pts)

points = 99.0_DFP
weights = 99.0_DFP
CALL GetQuadraturePoints_(obj=obj, points=points, weights=weights, &
                          nrow=nrow, ncol=ncol)

! Test 1: coordinates in the first row, zeros in rows 2 and 3
CALL OK(nrow .EQ. 3_I4B, "nrow is 3")
CALL OK(ncol .EQ. 2_I4B, "ncol is 2")
CALL OK(ALL(ABS(points(1, 1:ncol) - pts(1, :)) .LT. tol), "xi")
CALL OK(ALL(points(2:3, 1:ncol) .EQ. 0.0_DFP), "eta and zeta are zero")

! Test 2: entries outside nrow and ncol do not change
CALL OK(ALL(points(4, :) .EQ. 99.0_DFP), "extra row is untouched")
CALL OK(ALL(points(:, 3) .EQ. 99.0_DFP), "extra column is untouched")

END PROGRAM main

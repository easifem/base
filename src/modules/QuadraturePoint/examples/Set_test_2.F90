!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Testing Set with separate arrays for the points and the weights

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: GetXiDimension
USE QuadraturePoint_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj
REAL(DFP) :: points(3, 4), weights(4), w(4)
INTEGER(I4B) :: ii, tsize

points = RESHAPE([(REAL(ii, DFP), ii=1, 12)], [3, 4])
weights = [0.1_DFP, 0.2_DFP, 0.3_DFP, 0.4_DFP]

! Test 1: an empty object
CALL Check(3_I4B, 4_I4B, "3D, 4 points")

! Test 2: fewer coordinates and fewer points. The array of weights is larger
! than necessary.
CALL Check(1_I4B, 2_I4B, "1D, 2 points")

! Test 3: more points again
CALL Check(2_I4B, 3_I4B, "2D, 3 points")

! Test 4: change the points of an object, and keep its weights
CALL GetQuadratureWeights_(obj=obj, weights=w, tsize=tsize)
CALL Set(obj=obj, points=2.0_DFP * GetPoints(obj), weights=w)
CALL OK(ALL(GetPoints(obj) .EQ. 2.0_DFP * points(1:2, 1:3)), &
        "points from the same object")
CALL OK(ALL(w(1:3) .EQ. weights(1:3)), "weights from the same object")

CONTAINS

SUBROUTINE Check(txi, n, msg)
  INTEGER(I4B), INTENT(IN) :: txi, n
  CHARACTER(*), INTENT(IN) :: msg

  CALL Set(obj=obj, points=points(1:txi, 1:n), weights=weights)
  CALL OK(GetXiDimension(obj) .EQ. txi, msg//": coordinates")
  CALL OK(GetTotalQuadraturePoints(obj) .EQ. n, msg//": number of points")
  CALL OK(ALL(GetPoints(obj) .EQ. points(1:txi, 1:n)), msg//": points")
  CALL GetQuadratureWeights_(obj=obj, weights=w, tsize=tsize)
  CALL OK(tsize .EQ. n .AND. ALL(w(1:n) .EQ. weights(1:n)), &
          msg//": weights")
END SUBROUTINE Check

END PROGRAM main

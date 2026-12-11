!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing SetXmin, SetXmax, SetYmin, SetYmax, SetZmin, SetZmax

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: BoundingBox
USE BoundingBox_Method, ONLY: GetDiameterSqr
USE BoundingBox_Method, ONLY: SetXmax
USE BoundingBox_Method, ONLY: SetXmin
USE BoundingBox_Method, ONLY: SetYmax
USE BoundingBox_Method, ONLY: SetYmin
USE BoundingBox_Method, ONLY: SetZmax
USE BoundingBox_Method, ONLY: SetZmin
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(BoundingBox_) :: obj

! unit cube [0,1]^3; lim = [xmin, xmax, ymin, ymax, zmin, zmax]
obj = BoundingBox(nsd=3_I4B, lim=[0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                  1.0_DFP, 0.0_DFP, 1.0_DFP])

! Test 1: the lower limits; each call also updates the length
BLOCK
  CALL SetXmin(obj, -1.0_DFP)
  CALL OK(isSame(obj%l, [2.0_DFP, 1.0_DFP, 1.0_DFP]), "SetXmin: length")
  CALL SetYmin(obj, -2.0_DFP)
  CALL OK(isSame(obj%l, [2.0_DFP, 3.0_DFP, 1.0_DFP]), "SetYmin: length")
  CALL SetZmin(obj, -3.0_DFP)
  CALL OK(isSame(obj%l, [2.0_DFP, 3.0_DFP, 4.0_DFP]), "SetZmin: length")
  CALL OK(isSame(obj%box(1, :), [-1.0_DFP, -2.0_DFP, -3.0_DFP]), &
          "SetXmin, SetYmin, SetZmin: lower limits")
  CALL OK(isSame(obj%box(2, :), [1.0_DFP, 1.0_DFP, 1.0_DFP]), &
          "SetXmin, SetYmin, SetZmin: upper limits do not change")
END BLOCK

! Test 2: the upper limits; each call also updates the length
BLOCK
  CALL SetXmax(obj, 2.0_DFP)
  CALL OK(isSame(obj%l, [3.0_DFP, 3.0_DFP, 4.0_DFP]), "SetXmax: length")
  CALL SetYmax(obj, 3.0_DFP)
  CALL OK(isSame(obj%l, [3.0_DFP, 5.0_DFP, 4.0_DFP]), "SetYmax: length")
  CALL SetZmax(obj, 4.0_DFP)
  CALL OK(isSame(obj%l, [3.0_DFP, 5.0_DFP, 7.0_DFP]), "SetZmax: length")
  CALL OK(isSame(obj%box(1, :), [-1.0_DFP, -2.0_DFP, -3.0_DFP]), &
          "SetXmax, SetYmax, SetZmax: lower limits do not change")
  CALL OK(isSame(obj%box(2, :), [2.0_DFP, 3.0_DFP, 4.0_DFP]), &
          "SetXmax, SetYmax, SetZmax: upper limits")
END BLOCK

! Test 3: GetDiameterSqr uses the new lengths, 3^2 + 5^2 + 7^2 = 83
BLOCK
  CALL OK(ABS(GetDiameterSqr(obj) - 83.0_DFP) .LT. 1.0E-12_DFP, &
          "GetDiameterSqr after the set calls")
END BLOCK

CONTAINS

PURE FUNCTION isSame(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  !! Computed values
  REAL(DFP), INTENT(IN) :: b(:)
  !! Expected values
  LOGICAL(LGT) :: ans
  !! True if the values are equal up to a tolerance
  ans = ALL(ABS(a - b) .LT. 1.0E-12_DFP)
END FUNCTION isSame

END PROGRAM main

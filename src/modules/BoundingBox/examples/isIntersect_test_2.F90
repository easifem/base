!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that isIntersect does not depend on the argument order

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: OPERATOR(.isIntersect.)
USE BoundingBox_Method, ONLY: BoundingBox
USE BoundingBox_Method, ONLY: isIntersect
USE BoundingBox_Method, ONLY: isIntersectInX
USE BoundingBox_Method, ONLY: isIntersectInY
USE BoundingBox_Method, ONLY: isIntersectInZ
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(BoundingBox_) :: unitBox

! unit cube [0,1]^3; lim = [xmin, xmax, ymin, ymax, zmin, zmax]
unitBox = BoundingBox(nsd=3_I4B, lim=[0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                      1.0_DFP, 0.0_DFP, 1.0_DFP])

! Test 1: the second box contains the first one
BLOCK
  TYPE(BoundingBox_) :: big
  big = BoundingBox(nsd=3_I4B, lim=[-1.0_DFP, 2.0_DFP, -2.0_DFP, &
                                    3.0_DFP, -3.0_DFP, 4.0_DFP])
  CALL OK(isIntersectInX(unitBox, big), "isIntersectInX: unit, big")
  CALL OK(isIntersectInY(unitBox, big), "isIntersectInY: unit, big")
  CALL OK(isIntersectInZ(unitBox, big), "isIntersectInZ: unit, big")
  CALL OK(isIntersect(unitBox, big), "isIntersect: unit, big")
  CALL OK(unitBox.isIntersect.big, ".isIntersect.: unit, big")
  CALL OK(isIntersect(big, unitBox), "isIntersect: big, unit")
END BLOCK

! Test 2: crossing boxes, each longer than the other in one direction
BLOCK
  TYPE(BoundingBox_) :: bar
  bar = BoundingBox(nsd=3_I4B, lim=[-1.0_DFP, 2.0_DFP, 0.25_DFP, &
                                    0.75_DFP, 0.25_DFP, 0.75_DFP])
  CALL OK(isIntersect(unitBox, bar), "isIntersect: unit, bar")
  CALL OK(isIntersect(bar, unitBox), "isIntersect: bar, unit")
END BLOCK

! Test 3: boxes apart in z, in both argument orders
BLOCK
  TYPE(BoundingBox_) :: far
  far = BoundingBox(nsd=3_I4B, lim=[-1.0_DFP, 2.0_DFP, -1.0_DFP, &
                                    2.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(.NOT. isIntersectInZ(unitBox, far), "isIntersectInZ: above")
  CALL OK(.NOT. isIntersectInZ(far, unitBox), "isIntersectInZ: below")
  CALL OK(.NOT. isIntersect(unitBox, far), "isIntersect: unit, far")
  CALL OK(.NOT. isIntersect(far, unitBox), "isIntersect: far, unit")
END BLOCK

END PROGRAM main

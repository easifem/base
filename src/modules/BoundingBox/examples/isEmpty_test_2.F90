!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing isEmpty on the intersection of two boxes

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BoundingBox_Method, ONLY: OPERATOR(.Intersection.)
USE BoundingBox_Method, ONLY: BoundingBox
USE BoundingBox_Method, ONLY: isEmpty
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(BoundingBox_) :: unitBox

! unit cube [0,1]^3; lim = [xmin, xmax, ymin, ymax, zmin, zmax]
unitBox = BoundingBox(nsd=3_I4B, lim=[0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                      1.0_DFP, 0.0_DFP, 1.0_DFP])

! Test 1: boxes apart in one direction only
BLOCK
  TYPE(BoundingBox_) :: obj
  obj = BoundingBox(nsd=3_I4B, lim=[2.0_DFP, 3.0_DFP, 0.0_DFP, &
                                    1.0_DFP, 0.0_DFP, 1.0_DFP])
  CALL OK(isEmpty(unitBox.Intersection.obj), "isEmpty: apart in x")

  obj = BoundingBox(nsd=3_I4B, lim=[0.0_DFP, 1.0_DFP, 2.0_DFP, &
                                    3.0_DFP, 0.0_DFP, 1.0_DFP])
  CALL OK(isEmpty(unitBox.Intersection.obj), "isEmpty: apart in y")

  obj = BoundingBox(nsd=3_I4B, lim=[0.0_DFP, 1.0_DFP, 0.0_DFP, &
                                    1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(isEmpty(unitBox.Intersection.obj), "isEmpty: apart in z")
END BLOCK

! Test 2: boxes apart in all directions
BLOCK
  TYPE(BoundingBox_) :: obj
  obj = BoundingBox(nsd=3_I4B, lim=[2.0_DFP, 3.0_DFP, 2.0_DFP, &
                                    3.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(isEmpty(unitBox.Intersection.obj), "isEmpty: apart in x, y, z")
END BLOCK

! Test 3: overlapping boxes, and boxes that share a face, are not empty
BLOCK
  TYPE(BoundingBox_) :: obj
  obj = BoundingBox(nsd=3_I4B, lim=[0.5_DFP, 1.5_DFP, 0.5_DFP, &
                                    1.5_DFP, 0.5_DFP, 1.5_DFP])
  CALL OK(.NOT. isEmpty(unitBox.Intersection.obj), "isEmpty: overlap")

  obj = BoundingBox(nsd=3_I4B, lim=[1.0_DFP, 2.0_DFP, 0.0_DFP, &
                                    1.0_DFP, 0.0_DFP, 1.0_DFP])
  CALL OK(.NOT. isEmpty(unitBox.Intersection.obj), "isEmpty: shared face")
END BLOCK

END PROGRAM main

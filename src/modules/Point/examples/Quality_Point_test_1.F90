!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Quality_Point and Point_Quality return 0 for every measure

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE ReferencePoint_Method, ONLY: Initiate
USE ReferencePoint_Method, ONLY: Point_Quality
USE ReferencePoint_Method, ONLY: Quality_Point
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(ReferencePoint_) :: obj

CALL Initiate(obj=obj, nsd=3)

! Test 1: generic name
BLOCK
  CALL OK(ABS(Quality_Point(refelem=obj, xij=obj%xiJ, &
                            measure=QualityMeasure%area)) .LT. tol, &
          "Quality_Point: area")
  CALL OK(ABS(Quality_Point(refelem=obj, xij=obj%xiJ, &
                            measure=QualityMeasure%AspectRatio)) .LT. tol, &
          "Quality_Point: AspectRatio")
END BLOCK

! Test 2: specific name
BLOCK
  CALL OK(ABS(Point_Quality(refelem=obj, xij=obj%xiJ, &
                            measure=QualityMeasure%minAngle)) .LT. tol, &
          "Point_Quality: minAngle")
END BLOCK

END PROGRAM main

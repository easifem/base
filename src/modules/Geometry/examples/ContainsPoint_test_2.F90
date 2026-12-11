!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ContainsPoint for an element that is not supported
!
! Description:
!   ContainsPoint supports only triangles. For another element the
!   result is false and the program goes on. A debug build also prints
!   an error message.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ContainsPoint
USE ReferenceLine_Method, ONLY: ReferenceLine
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: quadrangle
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=2)
  CALL OK(.NOT. ContainsPoint(obj, obj%xij, [0.0_DFP, 0.0_DFP]), &
          "quadrangle is not supported")
END BLOCK

! Test 2: line
BLOCK
  TYPE(ReferenceLine_) :: obj
  obj = ReferenceLine(nsd=1)
  CALL OK(.NOT. ContainsPoint(obj, obj%xij, [0.0_DFP]), &
          "line is not supported")
END BLOCK

END PROGRAM main

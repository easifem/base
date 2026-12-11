!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Copy an empty reference element over a filled one
!
! Description:
!   Initiate(obj, anotherobj) makes obj equal to anotherobj. If xij or
!   topology is not allocated in anotherobj, obj must not keep its old
!   arrays. The assignment obj = anotherobj does the same.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: ASSIGNMENT(=)
USE ReferenceElement_Method, ONLY: Initiate
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTriangle_) :: tri
TYPE(ReferenceElement_) :: empty

tri = ReferenceTriangle(nsd=2)

! Test 1: Initiate
BLOCK
  TYPE(ReferenceElement_) :: obj
  CALL Initiate(obj, tri)
  CALL OK(ALLOCATED(obj%xij) .AND. ALLOCATED(obj%topology), &
          "Initiate: arrays of the triangle")

  CALL Initiate(obj, empty)
  CALL OK(obj%name .EQ. 0, "Initiate: name")
  CALL OK(.NOT. ALLOCATED(obj%xij), "Initiate: xij is not kept")
  CALL OK(.NOT. ALLOCATED(obj%topology), "Initiate: topology is not kept")

  CALL Initiate(obj, tri)
  CALL OK(obj%name .EQ. Triangle3 .AND. SIZE(obj%xij, 2) .EQ. 3 .AND. &
          SIZE(obj%topology) .EQ. 7, "Initiate: fill again")
END BLOCK

! Test 2: assignment
BLOCK
  TYPE(ReferenceElement_) :: obj
  obj = tri
  obj = empty
  CALL OK(.NOT. ALLOCATED(obj%xij), "assignment: xij is not kept")
  CALL OK(.NOT. ALLOCATED(obj%topology), "assignment: topology is not kept")
END BLOCK

END PROGRAM main

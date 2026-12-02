!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Copy a reference element with Initiate and assignment
!
! Description:
!   Initiate(obj, anotherobj) copies anotherobj into obj. The assignment
!   obj = anotherobj from ReferenceElement_Method does the same.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: ASSIGNMENT(=)
USE ReferenceElement_Method, ONLY: Initiate
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTriangle_) :: tri

tri = ReferenceTriangle(nsd=2)

! Test 1: Initiate copies all components
BLOCK
  TYPE(ReferenceElement_) :: obj
  CALL Initiate(obj, tri)
  CALL OK(obj%name .EQ. Triangle3, "Initiate: name")
  CALL OK(obj%xiDimension .EQ. 2 .AND. obj%nsd .EQ. 2 .AND. &
          obj%order .EQ. 1, "Initiate: xiDimension, nsd, order")
  CALL OK(ALL(obj%entityCounts .EQ. [3, 3, 1, 0]), "Initiate: entityCounts")
  CALL OK(obj%domainName .EQ. tri%domainName, "Initiate: domainName")
  CALL OK(MAXVAL(ABS(obj%xij - tri%xij)) .LT. 1.0E-12_DFP, &
          "Initiate: xij")
  CALL OK(SIZE(obj%topology) .EQ. SIZE(tri%topology), &
          "Initiate: topology size")
  CALL OK(ALL(obj%topology(7)%nptrs .EQ. [1, 2, 3]), &
          "Initiate: cell topology")
  CALL OK(ASSOCIATED(obj%highOrderElement), "Initiate: highOrderElement")
END BLOCK

! Test 2: assignment gives the same copy
BLOCK
  TYPE(ReferenceElement_) :: obj
  obj = tri
  CALL OK(obj%name .EQ. Triangle3 .AND. SIZE(obj%xij, 2) .EQ. 3, &
          "assignment: name and xij")
END BLOCK

END PROGRAM main

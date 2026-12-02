!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Build a reference topology with ReferenceTopology
!
! Description:
!   ReferenceTopology returns a ReferenceTopology_ with the given node
!   numbers and element type. The xi dimension comes from the element
!   type. The operator .NNE. and TotalNodesInElement return the number
!   of nodes, and Deallocate resets the object.

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: OPERATOR(.NNE.)
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: TotalNodesInElement
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTopology_) :: obj

! Test 1: a triangle topology
obj = ReferenceTopology(nptrs=[1, 2, 3], name=Triangle3)
CALL OK(ALL(obj%nptrs .EQ. [1, 2, 3]), "triangle: nptrs")
CALL OK(obj%name .EQ. Triangle3, "triangle: name")
CALL OK(obj%xiDimension .EQ. 2, "triangle: xiDimension")

! Test 2: number of nodes with .NNE. and TotalNodesInElement
CALL OK((.NNE.obj) .EQ. 3, ".NNE.")
CALL OK(TotalNodesInElement(obj) .EQ. 3, "TotalNodesInElement")

! Test 3: a line and a point topology
BLOCK
  TYPE(ReferenceTopology_) :: edge, vertex
  edge = ReferenceTopology(nptrs=[2, 3], name=Line2)
  vertex = ReferenceTopology(nptrs=[4], name=Point1)
  CALL OK(edge%xiDimension .EQ. 1 .AND. (.NNE.edge) .EQ. 2, "line")
  CALL OK(vertex%xiDimension .EQ. 0 .AND. (.NNE.vertex) .EQ. 1, "point")
END BLOCK

! Test 4: Deallocate resets the object; .NNE. is then 0
CALL DEALLOCATE (obj)
CALL OK(.NOT. ALLOCATED(obj%nptrs), "Deallocate: nptrs")
CALL OK(obj%name .EQ. 0_I4B .AND. obj%xiDimension .EQ. 0_I4B, &
        "Deallocate: name and xiDimension")
CALL OK((.NNE.obj) .EQ. 0, "Deallocate: .NNE. is 0")

END PROGRAM main

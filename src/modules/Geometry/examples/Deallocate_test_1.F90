!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Deallocate reference topologies and reference elements
!
! Description:
!   Deallocate frees a vector of ReferenceTopology_, and resets a
!   reference element to its default state: no coordinates, no
!   topology, zero counts and the "GENERAL" domain.

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Deallocate a vector of topologies
BLOCK
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)
  ALLOCATE (topo(2))
  topo(1) = ReferenceTopology(nptrs=[1, 2], name=Line2)
  topo(2) = ReferenceTopology(nptrs=[1, 2, 3], name=Triangle3)
  CALL DEALLOCATE (topo)
  CALL OK(.NOT. ALLOCATED(topo), "topology vector is deallocated")
END BLOCK

! Test 2: Deallocate an unallocated vector does nothing
BLOCK
  TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)
  CALL DEALLOCATE (topo)
  CALL OK(.NOT. ALLOCATED(topo), "unallocated vector stays unallocated")
END BLOCK

! Test 3: Deallocate a reference triangle
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL DEALLOCATE (obj)
  CALL OK(.NOT. ALLOCATED(obj%xij), "reference element: xij")
  CALL OK(.NOT. ALLOCATED(obj%topology), "reference element: topology")
  CALL OK(ALL(obj%entityCounts .EQ. 0), "reference element: entityCounts")
  CALL OK(obj%xiDimension .EQ. 0 .AND. obj%name .EQ. 0 .AND. &
          obj%order .EQ. 0 .AND. obj%nsd .EQ. 0, &
          "reference element: scalars are 0")
  CALL OK(obj%domainName .EQ. "GENERAL", "reference element: domainName")
  CALL OK(obj%interpolationPointType .EQ. Equidistance, &
          "reference element: interpolationPointType")
  CALL OK(.NOT. ASSOCIATED(obj%highOrderElement), &
          "reference element: highOrderElement")
END BLOCK

END PROGRAM main

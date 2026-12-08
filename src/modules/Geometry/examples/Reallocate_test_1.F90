!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Reallocate a vector of reference topologies
!
! Description:
!   Reallocate (specific name RefTopoReallocate) gives a vector of
!   ReferenceTopology_ of size n. Every entry is reset, also when the
!   size does not change.

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE ReferenceElement_Method, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTopology_), ALLOCATABLE :: topo(:)

! Test 1: allocate an unallocated vector
CALL Reallocate(topo, 3_I4B)
CALL OK(ALLOCATED(topo), "allocated")
CALL OK(SIZE(topo) .EQ. 3, "size 3")

! Test 2: same size; the entries are reset
topo(1) = ReferenceTopology(nptrs=[1, 2], name=Line2)
CALL Reallocate(topo, 3_I4B)
CALL OK(SIZE(topo) .EQ. 3, "same size kept")
CALL OK(.NOT. ALLOCATED(topo(1)%nptrs) .AND. topo(1)%name .EQ. 0, &
        "entry 1 is reset")

! Test 3: new size with the specific name
CALL RefTopoReallocate(topo, 5_I4B)
CALL OK(SIZE(topo) .EQ. 5, "size 5")

END PROGRAM main

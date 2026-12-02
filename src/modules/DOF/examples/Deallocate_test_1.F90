!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing DEALLOCATE (obj_Deallocate) of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! Test 1: deallocate an initiated object
BLOCK
  CALL Initiate(obj=obj, tNodes=[10, 5], names=["U", "P"], &
                spacecompo=[3, -1], timecompo=[1, 1], &
                storagefmt=FMT_NODES)
  CALL DEALLOCATE (obj)
  CALL OK(.NOT. ALLOCATED(obj%map), "map is deallocated")
  CALL OK(.NOT. ALLOCATED(obj%valMap), "valMap is deallocated")
END BLOCK

! Test 2: deallocate an empty object, nothing happens
BLOCK
  CALL DEALLOCATE (obj)
  CALL OK(.NOT. ALLOCATED(obj%map), "empty: map stays deallocated")
  CALL OK(.NOT. ALLOCATED(obj%valMap), &
          "empty: valMap stays deallocated")
END BLOCK
END PROGRAM main

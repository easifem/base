!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Initiate (obj_Initiate4) and assignment from an
! empty DOF_
!
! Copying an empty object must leave the destination empty too.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: ASSIGNMENT(=)
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: assignment from an empty object
BLOCK
  TYPE(DOF_) :: obj1, obj2
  CALL Initiate(obj=obj1, tNodes=[10], names=["U"], spacecompo=[3], &
                timecompo=[1], storagefmt=FMT_DOF)
  obj1 = obj2
  CALL OK(.NOT. ALLOCATED(obj1%map), "assignment: map is empty")
  CALL OK(.NOT. ALLOCATED(obj1%valMap), "assignment: valMap is empty")
  CALL OK(obj1%storageFMT .EQ. FMT_NODES, &
          "assignment: storageFMT copied")
END BLOCK

! Test 2: Initiate from an empty object
BLOCK
  TYPE(DOF_) :: obj1, obj2
  CALL Initiate(obj=obj1, tNodes=[4], names=["V"], spacecompo=[2], &
                timecompo=[3], storagefmt=FMT_DOF)
  CALL Initiate(obj1=obj1, obj2=obj2)
  CALL OK(.NOT. ALLOCATED(obj1%map), "Initiate: map is empty")
  CALL OK(.NOT. ALLOCATED(obj1%valMap), "Initiate: valMap is empty")
  CALL DEALLOCATE (obj1)
END BLOCK

END PROGRAM main

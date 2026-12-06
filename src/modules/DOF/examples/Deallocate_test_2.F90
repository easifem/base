!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that DEALLOCATE (obj_Deallocate) resets all fields
!
! After DEALLOCATE, every field of the object has its default value:
! `storageFMT` is `FMT_NODES`, `mapRow` and `valMapSize` are 0.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! Test 1: deallocate an object stored in FMT_DOF
BLOCK
  CALL Initiate(obj=obj, tNodes=[4], names=["V"], spacecompo=[2], &
                timecompo=[1], storagefmt=FMT_DOF)
  CALL DEALLOCATE (obj)
  CALL OK(obj%storageFMT .EQ. FMT_NODES, "storageFMT reset to default")
  CALL OK(obj%mapRow .EQ. 0, "mapRow reset to 0")
  CALL OK(obj%valMapSize .EQ. 0, "valMapSize reset to 0")
END BLOCK
END PROGRAM main

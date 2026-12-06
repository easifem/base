!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing NameToIndex (obj_NameToIndex)
!
! Two physical variables `U` and `P`. `NameToIndex` returns the index of
! each name, and 0 for an unknown name or an object that is not
! initiated.

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: NameToIndex
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! Test 1: known and unknown names
BLOCK
  CALL Initiate(obj=obj, tNodes=[10, 5], names=["U", "P"], &
                spacecompo=[3, -1], timecompo=[1, 1], &
                storagefmt=FMT_NODES)
  CALL OK(NameToIndex(obj, "U") .EQ. 1, "index of U is 1")
  CALL OK(NameToIndex(obj, "P") .EQ. 2, "index of P is 2")
  CALL OK(NameToIndex(obj, "T") .EQ. 0, "unknown name gives 0")
  CALL DEALLOCATE (obj)
END BLOCK

! Test 2: object that is not initiated
BLOCK
  CALL OK(NameToIndex(obj, "U") .EQ. 0, "empty object gives 0")
END BLOCK
END PROGRAM main

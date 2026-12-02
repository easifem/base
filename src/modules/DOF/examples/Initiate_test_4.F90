!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Initiate (obj_Initiate4) and assignment: copy a DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: ASSIGNMENT(=)
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj1, obj2

CALL Initiate(obj=obj2, tNodes=[10, 5], names=["U", "P"], &
              spacecompo=[3, -1], timecompo=[1, 1], storagefmt=FMT_DOF)

! Test 1: copy with Initiate
BLOCK
  CALL Initiate(obj1=obj1, obj2=obj2)
  CALL OK(obj1%storageFMT .EQ. FMT_DOF, "Initiate: storageFMT copied")
  CALL OK(ALL(obj1%map .EQ. obj2%map), "Initiate: map copied")
  CALL OK(ALL(obj1%valMap .EQ. obj2%valMap), "Initiate: valMap copied")
END BLOCK

! Test 2: copy with the assignment operator into a different object
BLOCK
  TYPE(DOF_) :: obj3
  CALL Initiate(obj=obj3, tNodes=[4], names=["V"], spacecompo=[2], &
                timecompo=[3], storagefmt=FMT_DOF)
  obj3 = obj2
  CALL OK(ALL(SHAPE(obj3%map) .EQ. SHAPE(obj2%map)), &
          "assignment: shape of map")
  CALL OK(ALL(obj3%map .EQ. obj2%map), "assignment: map copied")
  CALL OK(SIZE(obj3%valMap) .EQ. SIZE(obj2%valMap), &
          "assignment: size of valMap")
  CALL OK(ALL(obj3%valMap .EQ. obj2%valMap), &
          "assignment: valMap copied")
  CALL DEALLOCATE (obj3)
END BLOCK

CALL DEALLOCATE (obj1)
CALL DEALLOCATE (obj2)
END PROGRAM main

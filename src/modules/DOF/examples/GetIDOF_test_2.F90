!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetIDOF for a scalar with several time components
! (obj_GetIDOF2, obj_GetIDOF3, obj_GetIDOF4)

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetIDOF
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V: 2 space components, 1 time component (dofs 1, 2)
! P: scalar with 3 time components (dofs 3, 4, 5)
CALL Initiate(obj=obj, tNodes=[4_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 3_I4B], &
              storageFMT=FMT_NODES)

! Test 1: obj_GetIDOF2, one time component of the scalar
CALL OK(GetIDOF(obj=obj, ivar=2_I4B, spacecompo=1_I4B, &
                timecompo=3_I4B) .EQ. 5, "GetIDOF2: scalar, timecompo 3")

! Test 2: obj_GetIDOF3, all time components of the scalar
CALL OK(ALL(GetIDOF(obj=obj, ivar=2_I4B, spacecompo=1_I4B, &
                    timecompo=[1_I4B, 2_I4B, 3_I4B]) .EQ. [3, 4, 5]), &
        "GetIDOF3: scalar, timecompo(:)")

! Test 3: obj_GetIDOF4, the space component of the scalar
CALL OK(ALL(GetIDOF(obj=obj, ivar=2_I4B, spacecompo=[1_I4B], &
                    timecompo=2_I4B) .EQ. [4]), &
        "GetIDOF4: scalar, spacecompo(:)")

! Test 4: a vector variable is not changed by the fix
CALL OK(GetIDOF(obj=obj, ivar=1_I4B, spacecompo=2_I4B, &
                timecompo=1_I4B) .EQ. 2, "GetIDOF2: vector")

CALL DEALLOCATE (obj)
END PROGRAM main

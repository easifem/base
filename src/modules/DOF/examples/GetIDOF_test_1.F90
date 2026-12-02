!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetIDOF of DOF_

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

! V: 2 space and 2 time components, dofs 1 to 4
! The local dof of V is spacecompo + (timecompo - 1) * 2
! P: scalar, dof 5
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: local dof from space and time components, no obj
CALL OK(GetIDOF(spacecompo=2_I4B, timecompo=2_I4B, tspacecompo=2_I4B) &
        .EQ. 4, "GetIDOF: spacecompo, timecompo, tspacecompo")

! Test 2: several time components, no obj
CALL OK(ALL(GetIDOF(spacecompo=1_I4B, timecompo=[1_I4B, 2_I4B], &
                    tspacecompo=2_I4B) .EQ. [1, 3]), &
        "GetIDOF: timecompo(:), no obj")

! Test 3: several space components, no obj
CALL OK(ALL(GetIDOF(spacecompo=[1_I4B, 2_I4B], timecompo=1_I4B, &
                    tspacecompo=2_I4B) .EQ. [1, 2]), &
        "GetIDOF: spacecompo(:), no obj")

! Test 4: global dof of a physical variable from its components
CALL OK(GetIDOF(obj=obj, ivar=1_I4B, spacecompo=2_I4B, &
                timecompo=1_I4B) .EQ. 2, "GetIDOF: ivar, V(2, 1)")
CALL OK(GetIDOF(obj=obj, ivar=1_I4B, spacecompo=1_I4B, &
                timecompo=2_I4B) .EQ. 3, "GetIDOF: ivar, V(1, 2)")
CALL OK(GetIDOF(obj=obj, ivar=2_I4B, spacecompo=1_I4B, &
                timecompo=1_I4B) .EQ. 5, "GetIDOF: ivar, P")

! Test 5: several time components of a physical variable
CALL OK(ALL(GetIDOF(obj=obj, ivar=1_I4B, spacecompo=1_I4B, &
                    timecompo=[1_I4B, 2_I4B]) .EQ. [1, 3]), &
        "GetIDOF: ivar, timecompo(:)")

! Test 6: several space components of a physical variable
CALL OK(ALL(GetIDOF(obj=obj, ivar=1_I4B, spacecompo=[1_I4B, 2_I4B], &
                    timecompo=2_I4B) .EQ. [3, 4]), &
        "GetIDOF: ivar, spacecompo(:)")

! Test 7: global dof from the local dof of a physical variable
CALL OK(GetIDOF(obj=obj, ivar=1_I4B, idof=3_I4B) .EQ. 3, &
        "GetIDOF: ivar, local idof of V")
CALL OK(GetIDOF(obj=obj, ivar=2_I4B, idof=1_I4B) .EQ. 5, &
        "GetIDOF: ivar, local idof of P")

! Test 8: all global dofs of a physical variable
CALL OK(ALL(GetIDOF(obj=obj, ivar=1_I4B) .EQ. [1, 2, 3, 4]), &
        "GetIDOF: all dofs of V")
CALL OK(ALL(GetIDOF(obj=obj, ivar=2_I4B) .EQ. [5]), &
        "GetIDOF: all dofs of P")

! Test 9: scalar with 2 time components, dofs 1 and 2
CALL Initiate(obj=obj, tNodes=[3_I4B], names=["P"], &
              spacecompo=[-1_I4B], timecompo=[2_I4B], &
              storageFMT=FMT_NODES)
CALL OK(GetIDOF(obj=obj, ivar=1_I4B, spacecompo=1_I4B, &
                timecompo=2_I4B) .EQ. 2, "GetIDOF: scalar, timecompo 2")

CALL DEALLOCATE (obj)
END PROGRAM main

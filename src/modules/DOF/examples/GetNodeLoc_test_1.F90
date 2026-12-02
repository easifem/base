!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetNodeLoc of DOF_ in FMT_NODES storage

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V: 2 space and 2 time components (dofs 1 to 4), P: scalar (dof 5)
! In FMT_NODES the location of (node n, dof k) is (n - 1) * 5 + k
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: one node and one global dof
CALL OK(GetNodeLoc(obj=obj, nodenum=2_I4B, idof=3_I4B) .EQ. 8, &
        "GetNodeLoc: nodenum, idof")

! Test 2: several nodes and one global dof
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 3_I4B], idof=5_I4B) &
            .EQ. [5, 15]), "GetNodeLoc: nodenum(:), idof")

! Test 3: one node and several global dofs
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=2_I4B, idof=[1_I4B, 5_I4B]) &
            .EQ. [6, 10]), "GetNodeLoc: nodenum, idof(:)")

! Test 4: start, end and stride of a global dof
CALL OK(ALL(GetNodeLoc(obj=obj, idof=2_I4B) .EQ. [2, 15, 5]), &
        "GetNodeLoc: idof gives start, end, stride")

! Test 5: one node, physical variable and local dof
CALL OK(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=2_I4B, idof=1_I4B) &
        .EQ. 10, "GetNodeLoc: nodenum, ivar, idof")

! Test 6: several nodes, physical variable and local dof
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                       idof=4_I4B) .EQ. [4, 9]), &
        "GetNodeLoc: nodenum(:), ivar, idof")

! Test 7: one node, physical variable and space-time component
CALL OK(GetNodeLoc(obj=obj, nodenum=3_I4B, ivar=1_I4B, spacecompo=2_I4B, &
                   timecompo=2_I4B) .EQ. 14, &
        "GetNodeLoc: nodenum, ivar, spacecompo, timecompo")

! Test 8: several nodes, physical variable and space-time component
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=1_I4B, &
                       spacecompo=1_I4B, timecompo=2_I4B) .EQ. [3, 13]), &
        "GetNodeLoc: nodenum(:), ivar, spacecompo, timecompo")

! Test 9: one node, physical variable and several local dofs
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=1_I4B, &
                       idof=[1_I4B, 3_I4B]) .EQ. [6, 8]), &
        "GetNodeLoc: nodenum, ivar, idof(:)")

! Test 10: one node, a space component and several time components
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=1_I4B, &
                       spacecompo=2_I4B, timecompo=[1_I4B, 2_I4B]) &
            .EQ. [7, 9]), "GetNodeLoc: nodenum, timecompo(:)")

! Test 11: one node, several space components and a time component
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=1_I4B, &
                       spacecompo=[1_I4B, 2_I4B], timecompo=2_I4B) &
            .EQ. [8, 9]), "GetNodeLoc: nodenum, spacecompo(:)")

! Test 12: several nodes and several time components, node by node
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                       spacecompo=1_I4B, timecompo=[1_I4B, 2_I4B]) &
            .EQ. [1, 3, 6, 8]), "GetNodeLoc: nodenum(:), timecompo(:)")

! Test 13: several nodes and several space components, node by node
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                       spacecompo=[1_I4B, 2_I4B], timecompo=1_I4B) &
            .EQ. [1, 2, 6, 7]), "GetNodeLoc: nodenum(:), spacecompo(:)")

CALL DEALLOCATE (obj)
END PROGRAM main

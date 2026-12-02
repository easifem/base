!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetNodeLoc of DOF_ in FMT_DOF storage

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V: 2 space components on 4 nodes (dofs 1, 2), P: scalar on 2 nodes
! (dof 3). In FMT_DOF the values of dof 1 are at 1:4, of dof 2 at 5:8
! and of dof 3 at 9:10.
CALL Initiate(obj=obj, tNodes=[4_I4B, 2_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storageFMT=FMT_DOF)

! Test 1: one node and one global dof
CALL OK(GetNodeLoc(obj=obj, nodenum=3_I4B, idof=2_I4B) .EQ. 7, &
        "GetNodeLoc: nodenum, idof")

! Test 2: several nodes and one global dof
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 4_I4B], idof=1_I4B) &
            .EQ. [1, 4]), "GetNodeLoc: nodenum(:), idof")

! Test 3: one node and several global dofs
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=2_I4B, &
                       idof=[1_I4B, 2_I4B, 3_I4B]) .EQ. [2, 6, 10]), &
        "GetNodeLoc: nodenum, idof(:)")

! Test 4: start, end and stride of a global dof
CALL OK(ALL(GetNodeLoc(obj=obj, idof=2_I4B) .EQ. [5, 8, 1]), &
        "GetNodeLoc: idof 2 gives start, end, stride")
CALL OK(ALL(GetNodeLoc(obj=obj, idof=3_I4B) .EQ. [9, 10, 1]), &
        "GetNodeLoc: idof 3 gives start, end, stride")

! Test 5: one node, physical variable and local dof
CALL OK(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=2_I4B, idof=1_I4B) &
        .EQ. 10, "GetNodeLoc: nodenum, ivar, idof")

! Test 6: several nodes, physical variable and local dof
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                       idof=2_I4B) .EQ. [5, 6]), &
        "GetNodeLoc: nodenum(:), ivar, idof")

! Test 7: one node, physical variable and space-time component
CALL OK(GetNodeLoc(obj=obj, nodenum=4_I4B, ivar=1_I4B, spacecompo=2_I4B, &
                   timecompo=1_I4B) .EQ. 8, &
        "GetNodeLoc: nodenum, ivar, spacecompo, timecompo")

! Test 8: one node, physical variable and several local dofs
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=1_I4B, ivar=1_I4B, &
                       idof=[1_I4B, 2_I4B]) .EQ. [1, 5]), &
        "GetNodeLoc: nodenum, ivar, idof(:)")

! Test 9: scalar with 2 time components on 3 nodes, dofs 1 and 2
! The second time component of node 2 is at 3 + 2 = 5
CALL Initiate(obj=obj, tNodes=[3_I4B], names=["P"], &
              spacecompo=[-1_I4B], timecompo=[2_I4B], storageFMT=FMT_DOF)
CALL OK(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=1_I4B, spacecompo=1_I4B, &
                   timecompo=2_I4B) .EQ. 5, &
        "GetNodeLoc: scalar, spacecompo 1, timecompo 2")

CALL DEALLOCATE (obj)
END PROGRAM main

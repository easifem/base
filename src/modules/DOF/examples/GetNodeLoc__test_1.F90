!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetNodeLoc_ of DOF_ (no allocation) in FMT_NODES

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetNodeLoc_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj
INTEGER(I4B) :: ans(10), tsize

! V: 2 space and 2 time components (dofs 1 to 4), P: scalar (dof 5)
! In FMT_NODES the location of (node n, dof k) is (n - 1) * 5 + k
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: several nodes and one global dof
CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 3_I4B], idof=5_I4B, ans=ans, &
                 tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum(:), idof: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [5, 15]), "GetNodeLoc_: nodenum(:), idof")

! Test 2: one node and several global dofs
CALL GetNodeLoc_(obj=obj, nodenum=2_I4B, idof=[1_I4B, 5_I4B], ans=ans, &
                 tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum, idof(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [6, 10]), "GetNodeLoc_: nodenum, idof(:)")

! Test 3: several nodes, physical variable and local dof
CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                 idof=4_I4B, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum(:), ivar, idof: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [4, 9]), &
        "GetNodeLoc_: nodenum(:), ivar, idof")

! Test 4: several nodes, physical variable and space-time component
CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=1_I4B, &
                 spacecompo=1_I4B, timecompo=2_I4B, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum(:), spacecompo: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [3, 13]), &
        "GetNodeLoc_: nodenum(:), spacecompo, timecompo")

! Test 5: one node, physical variable and several local dofs
CALL GetNodeLoc_(obj=obj, nodenum=2_I4B, ivar=1_I4B, &
                 idof=[1_I4B, 3_I4B], ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum, ivar, idof(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [6, 8]), &
        "GetNodeLoc_: nodenum, ivar, idof(:)")

! Test 6: one node, a space component and several time components
CALL GetNodeLoc_(obj=obj, nodenum=2_I4B, ivar=1_I4B, spacecompo=2_I4B, &
                 timecompo=[1_I4B, 2_I4B], ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum, timecompo(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [7, 9]), &
        "GetNodeLoc_: nodenum, timecompo(:)")

! Test 7: one node, several space components and a time component
CALL GetNodeLoc_(obj=obj, nodenum=2_I4B, ivar=1_I4B, &
                 spacecompo=[1_I4B, 2_I4B], timecompo=2_I4B, ans=ans, &
                 tsize=tsize)
CALL OK(tsize .EQ. 2, "GetNodeLoc_: nodenum, spacecompo(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [8, 9]), &
        "GetNodeLoc_: nodenum, spacecompo(:)")

! Test 8: several nodes and several time components, node by node
CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                 spacecompo=1_I4B, timecompo=[1_I4B, 2_I4B], ans=ans, &
                 tsize=tsize)
CALL OK(tsize .EQ. 4, "GetNodeLoc_: nodenum(:), timecompo(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [1, 3, 6, 8]), &
        "GetNodeLoc_: nodenum(:), timecompo(:)")

! Test 9: several nodes and several space components, node by node
CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, &
                 spacecompo=[1_I4B, 2_I4B], timecompo=1_I4B, ans=ans, &
                 tsize=tsize)
CALL OK(tsize .EQ. 4, "GetNodeLoc_: nodenum(:), spacecompo(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [1, 2, 6, 7]), &
        "GetNodeLoc_: nodenum(:), spacecompo(:)")

! Test 10: 2D result, one column per node (NODES_FMT)
BLOCK
  INTEGER(I4B) :: ans2(5, 5), nrow, ncol
  CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 2_I4B], idof=[1_I4B, 5_I4B], &
                   ans=ans2, nrow=nrow, ncol=ncol, storageFMT=NODES_FMT)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, &
          "GetNodeLoc_: 2D, NODES_FMT: nrow, ncol")
  CALL OK(ALL(ans2(1:2, 1) .EQ. [1, 5]) .AND. &
          ALL(ans2(1:2, 2) .EQ. [6, 10]), "GetNodeLoc_: 2D, NODES_FMT")
END BLOCK

! Test 11: 2D result, one column per dof (DOF_FMT)
BLOCK
  INTEGER(I4B) :: ans2(5, 5), nrow, ncol
  CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 2_I4B], idof=[1_I4B, 5_I4B], &
                   ans=ans2, nrow=nrow, ncol=ncol, storageFMT=DOF_FMT)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, &
          "GetNodeLoc_: 2D, DOF_FMT: nrow, ncol")
  CALL OK(ALL(ans2(1:2, 1) .EQ. [1, 6]) .AND. &
          ALL(ans2(1:2, 2) .EQ. [5, 10]), "GetNodeLoc_: 2D, DOF_FMT")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

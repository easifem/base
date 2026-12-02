!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetIndex_ of DOF_ (no allocation)

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetIndex_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj
INTEGER(I4B) :: ans(20), tsize

! V: 2 space and 2 time components (dofs 1 to 4), P: scalar (dof 5)
! In FMT_NODES the location of (node n, dof k) is (n - 1) * 5 + k
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: all dofs at one node
CALL GetIndex_(obj=obj, nodenum=2_I4B, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 5, "GetIndex_: nodenum: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [6, 7, 8, 9, 10]), "GetIndex_: nodenum")

! Test 2: dofs of one physical variable at one node
CALL GetIndex_(obj=obj, nodenum=2_I4B, ivar=1_I4B, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 4, "GetIndex_: nodenum, ivar: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [6, 7, 8, 9]), "GetIndex_: nodenum, ivar")

! Test 3: all dofs at several nodes, node by node
CALL GetIndex_(obj=obj, nodenum=[1_I4B, 3_I4B], ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 10, "GetIndex_: nodenum(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [1, 2, 3, 4, 5, 11, 12, 13, 14, 15]), &
        "GetIndex_: nodenum(:)")

! Test 4: dofs of one physical variable at several nodes
CALL GetIndex_(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=2_I4B, ans=ans, &
               tsize=tsize)
CALL OK(tsize .EQ. 2, "GetIndex_: nodenum(:), ivar: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [5, 15]), "GetIndex_: nodenum(:), ivar")

! Test 5: GetIndex_ also accepts the arguments of GetNodeLoc_
CALL GetIndex_(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, idof=4_I4B, &
               ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2 .AND. ALL(ans(1:tsize) .EQ. [4, 9]), &
        "GetIndex_: nodenum(:), ivar, idof")
CALL GetIndex_(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=1_I4B, &
               spacecompo=1_I4B, timecompo=2_I4B, ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 2 .AND. ALL(ans(1:tsize) .EQ. [3, 13]), &
        "GetIndex_: nodenum(:), ivar, spacecompo, timecompo")

! Test 6: FMT_DOF storage, values of dof 1 at 1:4, dof 2 at 5:8,
! dof 3 at 9:10
CALL Initiate(obj=obj, tNodes=[4_I4B, 2_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storageFMT=FMT_DOF)

CALL GetIndex_(obj=obj, nodenum=[1_I4B, 2_I4B], ans=ans, tsize=tsize)
CALL OK(tsize .EQ. 6, "GetIndex_: FMT_DOF, nodenum(:): tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [1, 2, 5, 6, 9, 10]), &
        "GetIndex_: FMT_DOF, nodenum(:), dof by dof")

CALL GetIndex_(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B, ans=ans, &
               tsize=tsize)
CALL OK(tsize .EQ. 4, "GetIndex_: FMT_DOF, nodenum(:), ivar: tsize")
CALL OK(ALL(ans(1:tsize) .EQ. [1, 2, 5, 6]), &
        "GetIndex_: FMT_DOF, nodenum(:), ivar")

CALL DEALLOCATE (obj)
END PROGRAM main

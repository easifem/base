!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing GetNodeLoc for a scalar with several time components
! (obj_GetNodeLoc7 to obj_GetNodeLoc_13)

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: GetNodeLoc_
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj
INTEGER(I4B) :: buf(10), tsize

! V: 2 space components on 4 nodes (dofs 1, 2)
! P: scalar with 3 time components on 3 nodes (dofs 3, 4, 5)
! FMT_DOF: dof 1 at 1:4, dof 2 at 5:8, dof 3 at 9:11, dof 4 at 12:14,
! dof 5 at 15:17
CALL Initiate(obj=obj, tNodes=[4_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 3_I4B], &
              storageFMT=FMT_DOF)

! Test 1: obj_GetNodeLoc7, node 2, timecompo 3 (dof 5)
CALL OK(GetNodeLoc(obj=obj, nodenum=2_I4B, ivar=2_I4B, spacecompo=1_I4B, &
                   timecompo=3_I4B) .EQ. 16, "GetNodeLoc7: scalar")

! Test 2: obj_GetNodeLoc8 and obj_GetNodeLoc_8, timecompo 2 (dof 4)
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=2_I4B, &
                       spacecompo=1_I4B, timecompo=2_I4B) .EQ. [12, 14]), &
        "GetNodeLoc8: scalar")
CALL GetNodeLoc_(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=2_I4B, &
                 spacecompo=1_I4B, timecompo=2_I4B, ans=buf, tsize=tsize)
CALL OK(tsize .EQ. 2 .AND. ALL(buf(1:2) .EQ. [12, 14]), &
        "GetNodeLoc_8: scalar")

! Test 3: obj_GetNodeLoc10 and obj_GetNodeLoc_10, node 3, all time
! components
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=3_I4B, ivar=2_I4B, &
                       spacecompo=1_I4B, &
                       timecompo=[1_I4B, 2_I4B, 3_I4B]) &
            .EQ. [11, 14, 17]), "GetNodeLoc10: scalar")
CALL GetNodeLoc_(obj=obj, nodenum=3_I4B, ivar=2_I4B, spacecompo=1_I4B, &
                 timecompo=[1_I4B, 2_I4B, 3_I4B], ans=buf, tsize=tsize)
CALL OK(tsize .EQ. 3 .AND. ALL(buf(1:3) .EQ. [11, 14, 17]), &
        "GetNodeLoc_10: scalar")

! Test 4: obj_GetNodeLoc11 and obj_GetNodeLoc_11, node 1, timecompo 3
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=1_I4B, ivar=2_I4B, &
                       spacecompo=[1_I4B], timecompo=3_I4B) .EQ. [15]), &
        "GetNodeLoc11: scalar")
CALL GetNodeLoc_(obj=obj, nodenum=1_I4B, ivar=2_I4B, spacecompo=[1_I4B], &
                 timecompo=3_I4B, ans=buf, tsize=tsize)
CALL OK(tsize .EQ. 1 .AND. buf(1) .EQ. 15, "GetNodeLoc_11: scalar")

! Test 5: obj_GetNodeLoc12, nodes 1 and 2, timecompo 2 and 3; the
! result goes node by node
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=2_I4B, &
                       spacecompo=1_I4B, timecompo=[2_I4B, 3_I4B]) &
            .EQ. [12, 15, 13, 16]), "GetNodeLoc12: scalar")

! Test 6: obj_GetNodeLoc13, nodes 2 and 3, timecompo 2
CALL OK(ALL(GetNodeLoc(obj=obj, nodenum=[2_I4B, 3_I4B], ivar=2_I4B, &
                       spacecompo=[1_I4B], timecompo=2_I4B) &
            .EQ. [13, 14]), "GetNodeLoc13: scalar")

CALL DEALLOCATE (obj)
END PROGRAM main

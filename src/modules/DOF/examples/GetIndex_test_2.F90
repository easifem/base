!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetIndex of DOF_ in FMT_DOF storage

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetIndex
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

! Test 1: all dofs at one node
CALL OK(ALL(GetIndex(obj=obj, nodenum=2_I4B) .EQ. [2, 6, 10]), &
        "GetIndex: nodenum")

! Test 2: dofs of one physical variable at one node
CALL OK(ALL(GetIndex(obj=obj, nodenum=2_I4B, ivar=2_I4B) .EQ. [10]), &
        "GetIndex: nodenum, ivar")

! Test 3: all dofs at several nodes, dof by dof
CALL OK(ALL(GetIndex(obj=obj, nodenum=[1_I4B, 2_I4B]) .EQ. &
            [1, 2, 5, 6, 9, 10]), "GetIndex: nodenum(:)")

! Test 4: dofs of one physical variable at several nodes, dof by dof
CALL OK(ALL(GetIndex(obj=obj, nodenum=[1_I4B, 2_I4B], ivar=1_I4B) .EQ. &
            [1, 2, 5, 6]), "GetIndex: nodenum(:), ivar")

! Test 5: physical variable given by name, several nodes
CALL OK(ALL(GetIndex(obj=obj, nodenum=[3_I4B, 4_I4B], varname="V") .EQ. &
            [3, 4, 7, 8]), "GetIndex: nodenum(:), varname")

CALL DEALLOCATE (obj)
END PROGRAM main

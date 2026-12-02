!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing GetIndex of DOF_ in FMT_NODES storage

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: GetIndex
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

! Test 1: all dofs at one node
CALL OK(ALL(GetIndex(obj=obj, nodenum=2_I4B) .EQ. [6, 7, 8, 9, 10]), &
        "GetIndex: nodenum")

! Test 2: dofs of one physical variable at one node
CALL OK(ALL(GetIndex(obj=obj, nodenum=2_I4B, ivar=1_I4B) .EQ. &
            [6, 7, 8, 9]), "GetIndex: nodenum, ivar of V")
CALL OK(ALL(GetIndex(obj=obj, nodenum=2_I4B, ivar=2_I4B) .EQ. [10]), &
        "GetIndex: nodenum, ivar of P")

! Test 3: physical variable given by name
CALL OK(ALL(GetIndex(obj=obj, nodenum=2_I4B, varname="P") .EQ. [10]), &
        "GetIndex: nodenum, varname")

! Test 4: all dofs at several nodes, node by node
CALL OK(ALL(GetIndex(obj=obj, nodenum=[1_I4B, 3_I4B]) .EQ. &
            [1, 2, 3, 4, 5, 11, 12, 13, 14, 15]), "GetIndex: nodenum(:)")

! Test 5: dofs of one physical variable at several nodes
CALL OK(ALL(GetIndex(obj=obj, nodenum=[1_I4B, 3_I4B], ivar=2_I4B) .EQ. &
            [5, 15]), "GetIndex: nodenum(:), ivar")

! Test 6: physical variable given by name, several nodes
CALL OK(ALL(GetIndex(obj=obj, nodenum=[1_I4B, 3_I4B], varname="V") .EQ. &
            [1, 2, 3, 4, 11, 12, 13, 14]), "GetIndex: nodenum(:), varname")

! Test 7: GetIndex also accepts the arguments of GetNodeLoc
CALL OK(GetIndex(obj=obj, nodenum=2_I4B, ivar=2_I4B, idof=1_I4B) .EQ. 10, &
        "GetIndex: nodenum, ivar, idof")
CALL OK(GetIndex(obj=obj, nodenum=3_I4B, ivar=1_I4B, spacecompo=2_I4B, &
                 timecompo=2_I4B) .EQ. 14, &
        "GetIndex: nodenum, ivar, spacecompo, timecompo")

CALL DEALLOCATE (obj)
END PROGRAM main

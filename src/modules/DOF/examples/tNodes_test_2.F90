!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing obj .tNodes. varname returns the nodes of the
! variable (obj_tNodes3)

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE DOF_Method, ONLY: SIZE
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! U: 3 space components on 5 nodes (dofs 1 to 3),
! P: scalar on 2 nodes (dof 4), T: scalar on 7 nodes (dof 5)
CALL Initiate(obj=obj, tNodes=[5_I4B, 2_I4B, 7_I4B], &
              names=["U", "P", "T"], &
              spacecompo=[3_I4B, -1_I4B, -1_I4B], &
              timecompo=[1_I4B, 1_I4B, 1_I4B], storageFMT=FMT_NODES)

! Test 1: number of nodes of each variable given by name
CALL OK((obj.tNodes."U") .EQ. 5, "obj.tNodes.varname: U")
CALL OK((obj.tNodes."P") .EQ. 2, "obj.tNodes.varname: P")
CALL OK((obj.tNodes."T") .EQ. 7, "obj.tNodes.varname: T")

! Test 2: the same through SIZE(obj, varname)
CALL OK(SIZE(obj, "T") .EQ. 7, "SIZE(obj, varname): T")

! Test 3: an unknown name has no nodes
CALL OK((obj.tNodes."X") .EQ. 0, "obj.tNodes.varname: unknown name")

CALL DEALLOCATE (obj)
END PROGRAM main

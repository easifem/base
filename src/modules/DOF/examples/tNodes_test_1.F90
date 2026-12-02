!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .tNodes. and SIZE of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.tNodes.)
USE DOF_Method, ONLY: SIZE
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj, empty

! V: 2 space components on 4 nodes, P: scalar on 2 nodes
! dofs 1 and 2 belong to V, dof 3 belongs to P
CALL Initiate(obj=obj, tNodes=[4_I4B, 2_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[1_I4B, 1_I4B], &
              storageFMT=FMT_DOF)

! Test 1: total length of the vector, 4*2 + 2*1
CALL OK((.tNodes.obj) .EQ. 10, ".tNodes.obj: total length")
CALL OK(SIZE(obj) .EQ. 10, "SIZE(obj): total length")

! Test 2: number of nodes of one dof
CALL OK((obj.tNodes.1_I4B) .EQ. 4, "obj.tNodes.idof: dof 1")
CALL OK((obj.tNodes.3_I4B) .EQ. 2, "obj.tNodes.idof: dof 3")
CALL OK(SIZE(obj, 3_I4B) .EQ. 2, "SIZE(obj, idof): dof 3")

! Test 3: number of nodes of a physical variable given by name
CALL OK((obj.tNodes."V") .EQ. 4, "obj.tNodes.varname: V")
CALL OK((obj.tNodes."P") .EQ. 2, "obj.tNodes.varname: P")

! Test 4: sum of the number of nodes of several dofs
CALL OK((obj.tNodes.[1_I4B, 3_I4B]) .EQ. 6, "obj.tNodes.idof(:)")

! Test 5: an empty object has no nodes
CALL OK((.tNodes.empty) .EQ. 0, ".tNodes.obj: empty obj")

CALL DEALLOCATE (obj)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .tDOF. of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.tDOF.)
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V: 2 space and 2 time components (4 dofs), P: scalar (1 dof)
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: total number of dofs
CALL OK((.tDOF.obj) .EQ. 5, ".tDOF.obj")

! Test 2: number of dofs of a physical variable given by name
CALL OK((obj.tDOF."V") .EQ. 4, "obj.tDOF.name: V")
CALL OK((obj.tDOF."P") .EQ. 1, "obj.tDOF.name: P")
CALL OK((obj.tDOF."X") .EQ. 0, "obj.tDOF.name: unknown name")

! Test 3: number of dofs of a physical variable given by number
CALL OK((obj.tDOF.1_I4B) .EQ. 4, "obj.tDOF.ivar: V")
CALL OK((obj.tDOF.2_I4B) .EQ. 1, "obj.tDOF.ivar: P")

! Test 4: sum of the number of dofs of several physical variables
CALL OK((obj.tDOF.[1_I4B, 2_I4B]) .EQ. 5, "obj.tDOF.ivar(:): V and P")
CALL OK((obj.tDOF.[2_I4B]) .EQ. 1, "obj.tDOF.ivar(:): P only")

CALL DEALLOCATE (obj)
END PROGRAM main

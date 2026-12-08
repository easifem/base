!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing obj .tDOF. ivar(:) picks the listed variables
! (obj_tdof4)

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

! V: 2 space and 2 time components (4 dofs), P: scalar (1 dof),
! W: 3 space components (3 dofs)
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B, 3_I4B], &
              names=["V", "P", "W"], &
              spacecompo=[2_I4B, -1_I4B, 3_I4B], &
              timecompo=[2_I4B, 1_I4B, 1_I4B], storageFMT=FMT_NODES)

! Test 1: one variable that is not the first one
CALL OK((obj.tDOF.[3_I4B]) .EQ. 3, "obj.tDOF.ivar(:): W only")

! Test 2: two variables, not in storage order
CALL OK((obj.tDOF.[3_I4B, 2_I4B]) .EQ. 4, "obj.tDOF.ivar(:): W and P")

! Test 3: all variables
CALL OK((obj.tDOF.[1_I4B, 2_I4B, 3_I4B]) .EQ. 8, &
        "obj.tDOF.ivar(:): V, P and W")

CALL DEALLOCATE (obj)
END PROGRAM main

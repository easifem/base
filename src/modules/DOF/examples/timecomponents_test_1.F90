!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .timecomponents. and .ttimecomponents. of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.timecomponents.)
USE DOF_Method, ONLY: OPERATOR(.ttimecomponents.)
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V has 2 time components, P has 1 (time invariant)
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: time components of all physical variables
BLOCK
  INTEGER(I4B), ALLOCATABLE :: tc(:)
  tc = .timecomponents.obj
  CALL OK(SIZE(tc) .EQ. 2, ".timecomponents.obj: size")
  CALL OK(ALL(tc .EQ. [2, 1]), ".timecomponents.obj: values")
END BLOCK

! Test 2: time components of one physical variable
CALL OK((obj.timecomponents.1_I4B) .EQ. 2, "obj.timecomponents.ivar: V")
CALL OK((obj.timecomponents.2_I4B) .EQ. 1, "obj.timecomponents.ivar: P")

! Test 3: number of physical variables with more than 1 time component
CALL OK((.ttimecomponents.obj) .EQ. 1, ".ttimecomponents.obj")

CALL DEALLOCATE (obj)
END PROGRAM main

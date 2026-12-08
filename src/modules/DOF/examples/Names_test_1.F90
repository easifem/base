!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .Names. and .tNames. of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.Names.)
USE DOF_Method, ONLY: OPERATOR(.tNames.)
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj, empty

CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B], names=["V", "P"], &
              spacecompo=[2_I4B, -1_I4B], timecompo=[2_I4B, 1_I4B], &
              storageFMT=FMT_NODES)

! Test 1: number of physical variables
CALL OK((.tNames.obj) .EQ. 2, ".tNames.obj")
CALL OK((.tNames.empty) .EQ. 0, ".tNames.obj: empty obj")

! Test 2: names of all physical variables
BLOCK
  CHARACTER(1), ALLOCATABLE :: names(:)
  names = .Names.obj
  CALL OK(SIZE(names) .EQ. 2, ".Names.obj: size")
  CALL OK(ALL(names .EQ. ["V", "P"]), ".Names.obj: values")
END BLOCK

! Test 3: name of one physical variable
CALL OK((obj.Names.1_I4B) .EQ. "V", "obj.Names.ii: V")
CALL OK((obj.Names.2_I4B) .EQ. "P", "obj.Names.ii: P")

CALL DEALLOCATE (obj)
END PROGRAM main

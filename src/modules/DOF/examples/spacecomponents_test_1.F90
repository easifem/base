!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing .spacecomponents. and .tspacecomponents. of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE DOF_Method, ONLY: OPERATOR(.spacecomponents.)
USE DOF_Method, ONLY: OPERATOR(.tspacecomponents.)
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! V and W are vectors, P is a scalar (space component -1)
CALL Initiate(obj=obj, tNodes=[3_I4B, 3_I4B, 3_I4B], &
              names=["V", "P", "W"], &
              spacecompo=[2_I4B, -1_I4B, 3_I4B], &
              timecompo=[1_I4B, 1_I4B, 1_I4B], storageFMT=FMT_NODES)

! Test 1: space components of all physical variables
BLOCK
  INTEGER(I4B), ALLOCATABLE :: sc(:)
  sc = .spacecomponents.obj
  CALL OK(SIZE(sc) .EQ. 3, ".spacecomponents.obj: size")
  CALL OK(ALL(sc .EQ. [2, -1, 3]), ".spacecomponents.obj: values")
END BLOCK

! Test 2: space components of one physical variable
CALL OK((obj.spacecomponents.1_I4B) .EQ. 2, "obj.spacecomponents.ivar: V")
CALL OK((obj.spacecomponents.2_I4B) .EQ. -1, &
        "obj.spacecomponents.ivar: P")

! Test 3: number of physical variables with space components
CALL OK((.tspacecomponents.obj) .EQ. 2, ".tspacecomponents.obj")

CALL DEALLOCATE (obj)
END PROGRAM main

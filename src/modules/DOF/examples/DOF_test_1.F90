!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing the DOF constructor function (obj_Constructor1)

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: DOF
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

obj = DOF(tNodes=[10, 5], names=["U", "P"], spacecompo=[3, -1], &
          timecompo=[1, 1], storagefmt=FMT_NODES)

! Test 1: storage format
BLOCK
  CALL OK(obj%storageFMT .EQ. FMT_NODES, "storageFMT is FMT_NODES")
END BLOCK

! Test 2: map matches the one built by Initiate
BLOCK
  CALL OK(ALL(obj%map(1, :) .EQ. [ICHAR("U"), 3, 1, 3, 1, 10]), &
          "map row of U")
  CALL OK(ALL(obj%map(2, :) .EQ. [ICHAR("P"), -1, 1, 1, 4, 5]), &
          "map row of P")
  CALL OK(ALL(obj%map(3, :) .EQ. [0, 0, 0, 4, 5, 35]), &
          "map totals row")
END BLOCK

! Test 3: valMap
BLOCK
  CALL OK(ALL(obj%valMap .EQ. [1, 11, 21, 31, 36]), "values of valMap")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

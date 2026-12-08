!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Initiate (obj_Initiate1) of DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! Vector U with 3 space components on 10 nodes, scalar P on 5 nodes
CALL Initiate(obj=obj, tNodes=[10, 5], names=["U", "P"], &
              spacecompo=[3, -1], timecompo=[1, 1], storagefmt=FMT_NODES)

! Test 1: storage format
BLOCK
  CALL OK(obj%storageFMT .EQ. FMT_NODES, "storageFMT is FMT_NODES")
END BLOCK

! Test 2: shape of map, one row per variable plus the totals row
BLOCK
  CALL OK(SIZE(obj%map, 1) .EQ. 3 .AND. SIZE(obj%map, 2) .EQ. 6, &
          "map has shape (3, 6)")
END BLOCK

! Test 3: row of the vector variable U
BLOCK
  CALL OK(ALL(obj%map(1, :) .EQ. [ICHAR("U"), 3, 1, 3, 1, 10]), &
          "map row of U")
END BLOCK

! Test 4: row of the scalar variable P
BLOCK
  CALL OK(ALL(obj%map(2, :) .EQ. [ICHAR("P"), -1, 1, 1, 4, 5]), &
          "map row of P")
END BLOCK

! Test 5: totals row: 4 dofs, next index 5, 3*10 + 1*5 = 35 entries
BLOCK
  CALL OK(ALL(obj%map(3, :) .EQ. [0, 0, 0, 4, 5, 35]), &
          "map totals row")
END BLOCK

! Test 6: valMap holds the start of each dof plus the end
BLOCK
  INTEGER(I4B), PARAMETER :: expected(5) = [1, 11, 21, 31, 36]
  CALL OK(SIZE(obj%valMap) .EQ. 5, "size of valMap is tDOF + 1")
  CALL OK(ALL(obj%valMap .EQ. expected), "values of valMap")
END BLOCK

! Test 7: space-time variable with 2 space and 3 time components
BLOCK
  CALL Initiate(obj=obj, tNodes=[4], names=["V"], spacecompo=[2], &
                timecompo=[3], storagefmt=FMT_DOF)
  CALL OK(obj%storageFMT .EQ. FMT_DOF, "re-initiate: storageFMT")
  CALL OK(SIZE(obj%map, 1) .EQ. 2, "re-initiate: map has 2 rows")
  CALL OK(ALL(obj%map(1, :) .EQ. [ICHAR("V"), 2, 3, 6, 1, 4]), &
          "re-initiate: map row of V")
  CALL OK(ALL(obj%map(2, :) .EQ. [0, 0, 0, 6, 7, 24]), &
          "re-initiate: map totals row")
  CALL OK(ALL(obj%valMap .EQ. [1, 5, 9, 13, 17, 21, 25]), &
          "re-initiate: values of valMap")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

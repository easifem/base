!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing DOF_Pointer (obj_Constructor_1)

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: DOF_Pointer
USE GlobalData, ONLY: FMT_DOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(DOF_), POINTER :: obj

obj => NULL()
obj => DOF_Pointer(tNodes=[10, 5], names=["U", "P"], &
                   spacecompo=[3, -1], timecompo=[1, 1], &
                   storagefmt=FMT_DOF)

! Test 1: the pointer is associated
BLOCK
  CALL OK(ASSOCIATED(obj), "pointer is associated")
END BLOCK

! Test 2: the target is initiated
BLOCK
  CALL OK(obj%storageFMT .EQ. FMT_DOF, "storageFMT is FMT_DOF")
  CALL OK(ALL(obj%map(3, :) .EQ. [0, 0, 0, 4, 5, 35]), &
          "map totals row")
  CALL OK(ALL(obj%valMap .EQ. [1, 11, 21, 31, 36]), "values of valMap")
END BLOCK

! The caller owns the target: free the data, then the pointer
CALL DEALLOCATE (obj)
DEALLOCATE (obj)
END PROGRAM main

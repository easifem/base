!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Initiate (obj_Initiate3): allocate two vectors from DOF_

PROGRAM main
USE BaseType, ONLY: DOF_
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_NODES
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(DOF_) :: obj

! 3*10 + 1*5 = 35 entries in total
CALL Initiate(obj=obj, tNodes=[10, 5], names=["U", "P"], &
              spacecompo=[3, -1], timecompo=[1, 1], storagefmt=FMT_NODES)

! Test 1: both vectors get the total size and zero values
BLOCK
  REAL(DFP), ALLOCATABLE :: val1(:), val2(:)
  ALLOCATE (val2(4))
  val2 = 1.0_DFP
  CALL Initiate(val1=val1, val2=val2, obj=obj)
  CALL OK(SIZE(val1) .EQ. 35, "size of val1 is 35")
  CALL OK(SIZE(val2) .EQ. 35, "size of val2 is 35")
  CALL OK(ALL(val1 .EQ. 0.0_DFP), "val1 is zero")
  CALL OK(ALL(val2 .EQ. 0.0_DFP), "val2 is zero")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

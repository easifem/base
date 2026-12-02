!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Testing Initiate (obj_Initiate2): allocate a vector from DOF_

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

! Test 1: unallocated vector gets the total size and zero values
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  CALL Initiate(val=val, obj=obj)
  CALL OK(SIZE(val) .EQ. 35, "size of val is 35")
  CALL OK(ALL(val .EQ. 0.0_DFP), "val is zero")
END BLOCK

! Test 2: allocated vector of another size is resized and set to zero
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (val(3))
  val = 1.0_DFP
  CALL Initiate(val=val, obj=obj)
  CALL OK(SIZE(val) .EQ. 35, "resized val has size 35")
  CALL OK(ALL(val .EQ. 0.0_DFP), "resized val is zero")
END BLOCK

! Test 3: allocated vector of the same size is set to zero
BLOCK
  REAL(DFP), ALLOCATABLE :: val(:)
  ALLOCATE (val(35))
  val = 2.0_DFP
  CALL Initiate(val=val, obj=obj)
  CALL OK(SIZE(val) .EQ. 35, "same size val keeps size 35")
  CALL OK(ALL(val .EQ. 0.0_DFP), "same size val is zero")
END BLOCK

CALL DEALLOCATE (obj)
END PROGRAM main

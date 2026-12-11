!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Copy a FEVariable that has no values

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: copy of an uninitiated object into an uninitiated object
BLOCK
  TYPE(FEVariable_) :: obj1, obj2

  obj1 = obj2

  CALL OK(.NOT. obj1%isInit, "empty into empty: isInit is false")
  CALL OK(obj1%len .EQ. 0, "empty into empty: len is 0")
  CALL OK(obj1%capacity .EQ. 0, "empty into empty: capacity is 0")
  CALL OK(.NOT. ALLOCATED(obj1%val), "empty into empty: no allocation")
END BLOCK

! Test 2: copy of an uninitiated object into an initiated object
BLOCK
  TYPE(FEVariable_) :: obj1, obj2

  CALL Initiate(obj=obj1, s=[10], defineon=fevaropt%nodal, &
                vartype=fevaropt%space, rank=fevaropt%scalar, len=10)
  obj1 = obj2

  CALL OK(.NOT. obj1%isInit, "empty into full: isInit is false")
  CALL OK(obj1%len .EQ. 0, "empty into full: len is 0")
  CALL OK(obj1%capacity .EQ. 10, "empty into full: capacity is kept")
  CALL OK(SIZE(obj1%val) .EQ. 10, "empty into full: allocation is kept")
END BLOCK

! Test 3: an object that received an empty copy can be used again
BLOCK
  TYPE(FEVariable_) :: obj1, obj2, obj3

  CALL Initiate(obj=obj3, s=[2], defineon=fevaropt%nodal, &
                vartype=fevaropt%space, rank=fevaropt%scalar, len=2, &
                val=[1.0_DFP, 2.0_DFP])
  obj1 = obj2
  obj1 = obj3

  CALL OK(obj1%len .EQ. 2, "reuse: len is 2")
  CALL OK(ALL(obj1%val(1:2) .EQ. [1.0_DFP, 2.0_DFP]), "reuse: val")
END BLOCK

END PROGRAM main

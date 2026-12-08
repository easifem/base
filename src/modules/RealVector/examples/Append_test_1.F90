!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Append with a scalar value
!
! Append adds one real value at the end of a RealVector_. It works on a
! new (unallocated) object and on an object that already has values.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: Append
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: scalar to a new object
BLOCK
  TYPE(RealVector_) :: obj
  CALL Append(obj, 1.5_DFP)
  CALL OK(ALLOCATED(obj%val), "Append scalar: new obj, allocated")
  CALL OK(SIZE(obj%val) .EQ. 1, "Append scalar: new obj, size")
  CALL OK(obj%val(1) .EQ. 1.5_DFP, "Append scalar: new obj, val")
END BLOCK

! Test 2: scalar to an object with values
BLOCK
  TYPE(RealVector_) :: obj
  obj%val = [1.0_DFP, 2.0_DFP]
  CALL Append(obj, 3.0_DFP)
  CALL OK(SIZE(obj%val) .EQ. 3, "Append scalar: existing obj, size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
          "Append scalar: existing obj, val")
END BLOCK

! Test 3: repeated calls keep the order
BLOCK
  TYPE(RealVector_) :: obj
  CALL Append(obj, 1.0_DFP)
  CALL Append(obj, 2.0_DFP)
  CALL Append(obj, 3.0_DFP)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
          "Append scalar: repeated calls, val")
END BLOCK

! Test 4: scalar to an allocated object of size zero
BLOCK
  TYPE(RealVector_) :: obj
  ALLOCATE (obj%val(0))
  CALL Append(obj, -4.0_DFP)
  CALL OK(SIZE(obj%val) .EQ. 1, "Append scalar: size-zero obj, size")
  CALL OK(obj%val(1) .EQ. -4.0_DFP, "Append scalar: size-zero obj, val")
END BLOCK

END PROGRAM main

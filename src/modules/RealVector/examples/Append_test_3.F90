!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Append with another RealVector_
!
! Append adds the values of anotherobj at the end of obj. anotherobj is
! not changed. Both objects here have allocated values.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: Append
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: RealVector_ to an object with values
BLOCK
  TYPE(RealVector_) :: obj, other
  obj%val = [1.0_DFP, 2.0_DFP]
  other%val = [3.0_DFP, 4.0_DFP]
  CALL Append(obj, other)
  CALL OK(SIZE(obj%val) .EQ. 4, "Append obj: existing obj, size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]), &
          "Append obj: existing obj, val")
  CALL OK(ALL(other%val .EQ. [3.0_DFP, 4.0_DFP]), &
          "Append obj: anotherobj unchanged")
END BLOCK

! Test 2: RealVector_ to a new object
BLOCK
  TYPE(RealVector_) :: obj, other
  other%val = [5.0_DFP, 6.0_DFP, 7.0_DFP]
  CALL Append(obj, other)
  CALL OK(ALL(obj%val .EQ. [5.0_DFP, 6.0_DFP, 7.0_DFP]), &
          "Append obj: new obj, val")
END BLOCK

! Test 3: RealVector_ of size zero to an object with values
BLOCK
  TYPE(RealVector_) :: obj, other
  obj%val = [1.0_DFP, 2.0_DFP]
  ALLOCATE (other%val(0))
  CALL Append(obj, other)
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Append obj: size-zero anotherobj, val")
END BLOCK

END PROGRAM main

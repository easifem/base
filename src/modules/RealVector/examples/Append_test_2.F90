!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Append with a real array
!
! Append adds the entries of a real array at the end of a RealVector_.
! An empty array leaves an object with values unchanged. An empty array
! appended to a new object allocates it with size zero.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: Append
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: empty(0)

! Test 1: array to a new object
BLOCK
  TYPE(RealVector_) :: obj
  CALL Append(obj, [1.0_DFP, 2.0_DFP])
  CALL OK(SIZE(obj%val) .EQ. 2, "Append array: new obj, size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Append array: new obj, val")
END BLOCK

! Test 2: array to an object with values
BLOCK
  TYPE(RealVector_) :: obj
  obj%val = [1.0_DFP, 2.0_DFP]
  CALL Append(obj, [3.0_DFP, 4.0_DFP, 5.0_DFP])
  CALL OK(SIZE(obj%val) .EQ. 5, "Append array: existing obj, size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                            5.0_DFP]), "Append array: existing obj, val")
END BLOCK

! Test 3: empty array to an object with values
BLOCK
  TYPE(RealVector_) :: obj
  obj%val = [1.0_DFP, 2.0_DFP]
  CALL Append(obj, empty)
  CALL OK(SIZE(obj%val) .EQ. 2, "Append array: empty array, size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP]), &
          "Append array: empty array, val")
END BLOCK

! Test 4: empty array to a new object
BLOCK
  TYPE(RealVector_) :: obj
  CALL Append(obj, empty)
  CALL OK(ALLOCATED(obj%val), "Append array: both empty, allocated")
  CALL OK(SIZE(obj%val) .EQ. 0, "Append array: both empty, size")
END BLOCK

! Test 5: array to an allocated object of size zero
BLOCK
  TYPE(RealVector_) :: obj
  ALLOCATE (obj%val(0))
  CALL Append(obj, [7.0_DFP, 8.0_DFP])
  CALL OK(ALL(obj%val .EQ. [7.0_DFP, 8.0_DFP]), &
          "Append array: size-zero obj, val")
END BLOCK

END PROGRAM main

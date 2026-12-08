!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Allocate of RealVector_
!
! Allocate gives an object of the requested size, with all entries zero
! and the total dimension set to 1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ALLOCATE
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: SetTotalDimension
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: Allocate an unallocated object
BLOCK
  CALL SetTotalDimension(obj, 2_I4B)
  CALL ALLOCATE(obj, 3_I4B)
  CALL OK(Size(obj) .EQ. 3, "Allocate: Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Allocate: values are zero")
  CALL OK(GetTotalDimension(obj) .EQ. 1, "Allocate: total dimension")
END BLOCK

! Test 2: Allocate with the same size zeroes the old data
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ALLOCATE(obj, 3_I4B)
  CALL OK(Size(obj) .EQ. 3, "Allocate(same size): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Allocate(same size): zeroed")
END BLOCK

! Test 3: Allocate with another size resizes the object
BLOCK
  obj%val = 5.0_DFP
  CALL ALLOCATE(obj, 6_I4B)
  CALL OK(Size(obj) .EQ. 6, "Allocate(new size): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Allocate(new size): zeroed")
END BLOCK

! Test 4: Allocate with zero size gives an allocated empty object
BLOCK
  CALL ALLOCATE(obj, 0_I4B)
  CALL OK(Size(obj) .EQ. 0, "Allocate(0): Size")
  CALL OK(ALLOCATED(obj%val), "Allocate(0): val is allocated")
END BLOCK

END PROGRAM main

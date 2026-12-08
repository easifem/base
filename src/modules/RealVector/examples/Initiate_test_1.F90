!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Initiate of RealVector_ with sizes and bounds
!
! Covers Initiate(obj, tSize), Initiate(obj(:), tSize(:)) and
! Initiate(obj, a, b). Each call sets all entries to zero.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Initiate(obj, tSize) gives a zero vector of size tSize
BLOCK
  TYPE(RealVector_) :: obj
  CALL Initiate(obj=obj, tSize=4_I4B)
  CALL OK(Size(obj) .EQ. 4, "Initiate(tSize): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate(tSize): values are zero")
END BLOCK

! Test 2: Initiate(obj, tSize) zeroes old data
BLOCK
  TYPE(RealVector_) :: obj
  CALL Initiate(obj=obj, tSize=2_I4B)
  obj%val = [1.0_DFP, 2.0_DFP]
  CALL Initiate(obj=obj, tSize=2_I4B)
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate(tSize): old data zeroed")
END BLOCK

! Test 3: Initiate(obj(:), tSize(:)) sets the size of each item
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: obj(:)
  CALL Initiate(obj=obj, tSize=[2_I4B, 0_I4B, 3_I4B])
  CALL OK(SIZE(obj) .EQ. 3, "Initiate(tSize(:)): SIZE(obj)")
  CALL OK(Size(obj(1)) .EQ. 2, "Initiate(tSize(:)): Size(obj(1))")
  CALL OK(Size(obj(2)) .EQ. 0, "Initiate(tSize(:)): Size(obj(2))")
  CALL OK(Size(obj(3)) .EQ. 3, "Initiate(tSize(:)): Size(obj(3))")
  CALL OK(ALL(obj(3)%val .EQ. 0.0_DFP), "Initiate(tSize(:)): zero")
END BLOCK

! Test 4: Initiate(obj(:), tSize(:)) resizes an allocated array
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: obj(:)
  CALL Initiate(obj=obj, tSize=[2_I4B])
  CALL Initiate(obj=obj, tSize=[1_I4B, 1_I4B])
  CALL OK(SIZE(obj) .EQ. 2, "Initiate(tSize(:)): resized")
  CALL OK(Size(obj(2)) .EQ. 1, "Initiate(tSize(:)): new item size")
END BLOCK

! Test 5: Initiate(obj, a, b) sets the bounds of val
BLOCK
  TYPE(RealVector_) :: obj
  CALL Initiate(obj=obj, a=0_I4B, b=3_I4B)
  CALL OK(LBOUND(obj%val, 1) .EQ. 0, "Initiate(a, b): lower bound")
  CALL OK(UBOUND(obj%val, 1) .EQ. 3, "Initiate(a, b): upper bound")
  CALL OK(Size(obj) .EQ. 4, "Initiate(a, b): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate(a, b): values are zero")
END BLOCK

! Test 6: Initiate(obj, a, b) with b < a gives an empty vector
BLOCK
  TYPE(RealVector_) :: obj
  CALL Initiate(obj=obj, a=2_I4B, b=1_I4B)
  CALL OK(ALLOCATED(obj%val), "Initiate(b < a): allocated")
  CALL OK(Size(obj) .EQ. 0, "Initiate(b < a): Size")
END BLOCK

END PROGRAM main

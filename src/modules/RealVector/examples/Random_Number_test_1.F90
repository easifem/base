!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing RANDOM_NUMBER of RealVector_
!
! RANDOM_NUMBER allocates the object and fills it with values in [0, 1).

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: RANDOM_NUMBER
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: RANDOM_NUMBER(obj, tsize) for one object
BLOCK
  TYPE(RealVector_) :: obj
  CALL RANDOM_NUMBER(obj=obj, tsize=10_I4B)
  CALL OK(Size(obj) .EQ. 10, "RANDOM_NUMBER(tsize): Size")
  CALL OK(ALL(obj%val .GE. 0.0_DFP .AND. obj%val .LT. 1.0_DFP), &
          "RANDOM_NUMBER(tsize): values in [0, 1)")
END BLOCK

! Test 2: RANDOM_NUMBER(obj(:), tsize(:)) for an array of objects
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: obj(:)
  CALL RANDOM_NUMBER(obj=obj, tsize=[3_I4B, 5_I4B])
  CALL OK(SIZE(obj) .EQ. 2, "RANDOM_NUMBER(tsize(:)): SIZE(obj)")
  CALL OK(Size(obj(1)) .EQ. 3, "RANDOM_NUMBER(tsize(:)): Size(obj(1))")
  CALL OK(Size(obj(2)) .EQ. 5, "RANDOM_NUMBER(tsize(:)): Size(obj(2))")
  CALL OK(ALL(obj(2)%val .GE. 0.0_DFP .AND. obj(2)%val .LT. 1.0_DFP), &
          "RANDOM_NUMBER(tsize(:)): values in [0, 1)")
END BLOCK

! Test 3: RANDOM_NUMBER(obj(:), tsize(:)) resizes an allocated array
BLOCK
  TYPE(RealVector_), ALLOCATABLE :: obj(:)
  CALL RANDOM_NUMBER(obj=obj, tsize=[2_I4B])
  CALL RANDOM_NUMBER(obj=obj, tsize=[1_I4B, 1_I4B, 4_I4B])
  CALL OK(SIZE(obj) .EQ. 3, "RANDOM_NUMBER(tsize(:)): resized")
  CALL OK(Size(obj(3)) .EQ. 4, "RANDOM_NUMBER(tsize(:)): new item")
END BLOCK

END PROGRAM main

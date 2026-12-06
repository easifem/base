!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Size on a type that extends RealVector_
!
! Size takes CLASS(RealVector_), so it accepts an extended type and a
! polymorphic dummy argument.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(RealVector_) :: MyVector_
  INTEGER(I4B) :: tag = 0
END TYPE MyVector_

! Test 1: Size of an extended type
BLOCK
  TYPE(MyVector_) :: obj
  CALL OK(Size(obj) .EQ. 0, "Size: extended type, unallocated")
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL OK(Size(obj) .EQ. 3, "Size: extended type")
  CALL OK(Size(obj, 1_I4B) .EQ. 3, "Size: extended type, Dims=1")
END BLOCK

! Test 2: Size through a CLASS(RealVector_) dummy
BLOCK
  TYPE(MyVector_) :: obj
  obj%val = [1.0_DFP, 2.0_DFP]
  CALL OK(GetSize(obj) .EQ. 2, "Size: CLASS dummy")
END BLOCK

CONTAINS

FUNCTION GetSize(obj) RESULT(ans)
  CLASS(RealVector_), INTENT(IN) :: obj
  !! vector of any extended type
  INTEGER(I4B) :: ans
  !! number of values
  ans = Size(obj)
END FUNCTION GetSize

END PROGRAM main

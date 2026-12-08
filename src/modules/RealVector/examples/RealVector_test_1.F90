!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing the RealVector function

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: RealVector
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: RealVector(tSize) gives a zero vector of size tSize
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector(4_I4B)
  CALL OK(Size(obj) .EQ. 4, "RealVector(tSize): Size")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "RealVector(tSize): values are zero")
  CALL OK(GetTotalDimension(obj) .EQ. 1, &
          "RealVector(tSize): total dimension")
END BLOCK

! Test 2: RealVector(val) copies an integer vector
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([1_I4B, -2_I4B, 3_I4B])
  CALL OK(Size(obj) .EQ. 3, "RealVector(int val): Size")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, -2.0_DFP, 3.0_DFP]), &
          "RealVector(int val): values")
END BLOCK

! Test 3: RealVector(val) copies a real vector
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([0.5_DFP, 1.5_DFP])
  CALL OK(Size(obj) .EQ. 2, "RealVector(real val): Size")
  CALL OK(ALL(obj%val .EQ. [0.5_DFP, 1.5_DFP]), &
          "RealVector(real val): values")
END BLOCK

END PROGRAM main

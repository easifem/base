!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing SetTotalDimension and GetTotalDimension of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: SetTotalDimension
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: the default value is 1
BLOCK
  CALL OK(GetTotalDimension(obj) .EQ. 1, "GetTotalDimension: default")
END BLOCK

! Test 2: an unallocated obj can be set
BLOCK
  CALL SetTotalDimension(obj, 3_I4B)
  CALL OK(GetTotalDimension(obj) .EQ. 3, "SetTotalDimension: unallocated")
END BLOCK

! Test 3: the data is not changed
BLOCK
  CALL Initiate(obj=obj, tSize=3_I4B)
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL SetTotalDimension(obj, 2_I4B)
  CALL OK(GetTotalDimension(obj) .EQ. 2, "SetTotalDimension: new value")
  CALL OK(Size(obj) .EQ. 3, "SetTotalDimension: Size is not changed")
  CALL OK(ALL(obj%val .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), &
          "SetTotalDimension: values are not changed")
END BLOCK

! Test 4: Initiate resets the total dimension to 1
BLOCK
  CALL Initiate(obj=obj, tSize=2_I4B)
  CALL OK(GetTotalDimension(obj) .EQ. 1, "Initiate: resets to 1")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing Allocate when val has a lower bound other than 1

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ALLOCATE
USE RealVector_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: Initiate(tSize) after Initiate(a, b) with the same size
BLOCK
  CALL Initiate(obj=obj, a=0_I4B, b=2_I4B)
  obj%val = 7.0_DFP
  CALL Initiate(obj=obj, tSize=3_I4B)
  CALL OK(LBOUND(obj%val, 1) .EQ. 1, "Initiate: lower bound is 1")
  CALL OK(UBOUND(obj%val, 1) .EQ. 3, "Initiate: upper bound is 3")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate: all values are zero")
END BLOCK

! Test 2: ALLOCATE after Initiate(a, b) with the same size
BLOCK
  CALL Initiate(obj=obj, a=-1_I4B, b=1_I4B)
  obj%val = 7.0_DFP
  CALL ALLOCATE (obj, 3_I4B)
  CALL OK(LBOUND(obj%val, 1) .EQ. 1, "ALLOCATE: lower bound is 1")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "ALLOCATE: all values are zero")
END BLOCK

DEALLOCATE (obj%val)
END PROGRAM main

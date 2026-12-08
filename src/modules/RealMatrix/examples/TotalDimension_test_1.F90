!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing TotalDimension and SetTotalDimension of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: DEALLOCATE
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: SetTotalDimension
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

! Test 1: a new object has total dimension 0
BLOCK
  CALL OK(TotalDimension(obj) .EQ. 0, "TotalDimension: default is 0")
END BLOCK

! Test 2: Initiate sets total dimension to 2
BLOCK
  CALL Initiate(obj, [2_I4B, 2_I4B])
  CALL OK(TotalDimension(obj) .EQ. 2, "TotalDimension: after Initiate")
END BLOCK

! Test 3: SetTotalDimension stores the given value
BLOCK
  CALL SetTotalDimension(obj, 5_I4B)
  CALL OK(TotalDimension(obj) .EQ. 5, "SetTotalDimension: value is set")
END BLOCK

! Test 4: Deallocate resets total dimension to 0
BLOCK
  CALL DEALLOCATE(obj)
  CALL OK(TotalDimension(obj) .EQ. 0, &
          "TotalDimension: after Deallocate")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Set of RealMatrix_ with one scalar value

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Set
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

CALL Initiate(obj, [2_I4B, 3_I4B])

! Test 1: Set with a scalar writes it to every entry
BLOCK
  CALL Set(obj, 5.0_DFP)
  CALL OK(ALL(obj%val .EQ. 5.0_DFP), "Set6: all entries are 5")
END BLOCK

! Test 2: assignment of a scalar does the same
BLOCK
  obj = 3.0_DFP
  CALL OK(ALL(obj%val .EQ. 3.0_DFP), "Set6: assignment of 3")
END BLOCK

! Test 3: the shape does not change
BLOCK
  CALL OK(ALL(SHAPE(obj%val) .EQ. [2, 3]), "Set6: shape is kept")
END BLOCK

END PROGRAM main

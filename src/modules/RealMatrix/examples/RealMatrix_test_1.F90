!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing the RealMatrix constructor function

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: RealMatrix
USE RealMatrix_Method, ONLY: Shape
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

obj = RealMatrix([3_I4B, 2_I4B])

! Test 1: shape of the new matrix
BLOCK
  CALL OK(ALL(Shape(obj) .EQ. [3, 2]), "RealMatrix: shape")
END BLOCK

! Test 2: entries are zero
BLOCK
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "RealMatrix: entries are zero")
END BLOCK

! Test 3: total dimension is 2
BLOCK
  CALL OK(TotalDimension(obj) .EQ. 2, "RealMatrix: total dimension")
END BLOCK

END PROGRAM main

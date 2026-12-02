!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Shape of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: DEALLOCATE
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Shape
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealMatrix_) :: obj

! Test 1: an empty matrix has shape [0, 0]
BLOCK
  CALL OK(ALL(Shape(obj) .EQ. [0, 0]), "Shape: empty matrix")
END BLOCK

! Test 2: shape of a 2 x 3 matrix
BLOCK
  CALL Initiate(obj, [2_I4B, 3_I4B])
  CALL OK(ALL(Shape(obj) .EQ. [2, 3]), "Shape: 2 x 3 matrix")
END BLOCK

! Test 3: shape after Deallocate is [0, 0]
BLOCK
  CALL DEALLOCATE(obj)
  CALL OK(ALL(Shape(obj) .EQ. [0, 0]), "Shape: after Deallocate")
END BLOCK

END PROGRAM main

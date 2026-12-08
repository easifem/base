!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate of RealMatrix_ with a shape or nrow and ncol

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Shape
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Initiate with a shape array
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, [2_I4B, 3_I4B])
  CALL OK(ALL(Shape(obj) .EQ. [2, 3]), "Initiate1: shape")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate1: entries are zero")
  CALL OK(TotalDimension(obj) .EQ. 2, "Initiate1: total dimension")
END BLOCK

! Test 2: Initiate with nrow and ncol
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, 4_I4B, 1_I4B)
  CALL OK(ALL(Shape(obj) .EQ. [4, 1]), "Initiate2: shape")
  CALL OK(ALL(obj%val .EQ. 0.0_DFP), "Initiate2: entries are zero")
  CALL OK(TotalDimension(obj) .EQ. 2, "Initiate2: total dimension")
END BLOCK

! Test 3: Initiate with zero rows gives an empty matrix
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, 0_I4B, 3_I4B)
  CALL OK(ALL(Shape(obj) .EQ. [0, 3]), "Initiate2: zero rows")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate of RealMatrix_ from a 2D array

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Shape
USE RealMatrix_Method, ONLY: TotalDimension
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: val(2, 3)

val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              [2, 3])

! Test 1: Initiate copies the array
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, val)
  CALL OK(ALL(Shape(obj) .EQ. [2, 3]), "Initiate5: shape")
  CALL OK(ALL(obj%val .EQ. val), "Initiate5: values")
  CALL OK(TotalDimension(obj) .EQ. 2, "Initiate5: total dimension")
END BLOCK

! Test 2: assignment from a 2D array does the same
BLOCK
  TYPE(RealMatrix_) :: obj
  obj = val
  CALL OK(ALL(obj%val .EQ. val), "Initiate5: assignment")
  CALL OK(TotalDimension(obj) .EQ. 2, "Initiate5: assignment tdim")
END BLOCK

! Test 3: Initiate again with a new shape replaces the data
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, val)
  CALL Initiate(obj, TRANSPOSE(val))
  CALL OK(ALL(Shape(obj) .EQ. [3, 2]), "Initiate5: new shape")
  CALL OK(ALL(obj%val .EQ. TRANSPOSE(val)), "Initiate5: new values")
END BLOCK

END PROGRAM main

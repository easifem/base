!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Eye for RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE BaseType, ONLY: TypeRealMatrix
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: ASSIGNMENT(=)
USE RealMatrix_Method, ONLY: Eye
USE RealMatrix_Method, ONLY: Shape
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Eye(3) is the 3 x 3 identity matrix
BLOCK
  TYPE(RealMatrix_) :: obj
  REAL(DFP) :: expected(3, 3)
  INTEGER(I4B) :: ii
  expected = 0.0_DFP
  DO ii = 1, 3
    expected(ii, ii) = 1.0_DFP
  END DO
  obj = Eye(3_I4B, TypeRealMatrix)
  CALL OK(ALL(Shape(obj) .EQ. [3, 3]), "Eye: shape")
  CALL OK(ALL(obj%val .EQ. expected), "Eye: identity values")
END BLOCK

! Test 2: Eye(1) is [1]
BLOCK
  TYPE(RealMatrix_) :: obj
  obj = Eye(1_I4B, TypeRealMatrix)
  CALL OK(ALL(Shape(obj) .EQ. [1, 1]), "Eye: 1 x 1 shape")
  CALL OK(obj%val(1, 1) .EQ. 1.0_DFP, "Eye: 1 x 1 value")
END BLOCK

END PROGRAM main

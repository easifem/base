!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate of a vector of RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: Shape
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: every matrix in the vector gets the same shape
BLOCK
  TYPE(RealMatrix_) :: obj(3)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  CALL Initiate(obj, [2_I4B, 3_I4B])
  isok = .TRUE.
  DO ii = 1, 3
    isok = isok .AND. ALL(Shape(obj(ii)) .EQ. [2, 3])
  END DO
  CALL OK(isok, "Initiate3: same shape for all")
END BLOCK

! Test 2: row ii of dims gives the shape of obj(ii)
BLOCK
  TYPE(RealMatrix_) :: obj(3)
  INTEGER(I4B) :: dims(3, 2)
  dims(1, :) = [2, 2]
  dims(2, :) = [4, 1]
  dims(3, :) = [1, 5]
  CALL Initiate(obj, dims)
  CALL OK(ALL(Shape(obj(1)) .EQ. [2, 2]), "Initiate4: shape of obj(1)")
  CALL OK(ALL(Shape(obj(2)) .EQ. [4, 1]), "Initiate4: shape of obj(2)")
  CALL OK(ALL(Shape(obj(3)) .EQ. [1, 5]), "Initiate4: shape of obj(3)")
END BLOCK

END PROGRAM main

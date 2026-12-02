!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing RANDOM_NUMBER for RealMatrix_

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealMatrix_Method, ONLY: Initiate
USE RealMatrix_Method, ONLY: RANDOM_NUMBER
USE RealMatrix_Method, ONLY: Shape
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: m and n give an m x n matrix with values in [0, 1)
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL RANDOM_NUMBER(obj, 2_I4B, 3_I4B)
  CALL OK(ALL(Shape(obj) .EQ. [2, 3]), "RANDOM_NUMBER: m x n shape")
  CALL OK(ALL(obj%val .GE. 0.0_DFP .AND. obj%val .LT. 1.0_DFP), &
          "RANDOM_NUMBER: values in [0, 1)")
END BLOCK

! Test 2: only m gives an m x m matrix
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL RANDOM_NUMBER(obj, m=3_I4B)
  CALL OK(ALL(Shape(obj) .EQ. [3, 3]), "RANDOM_NUMBER: m x m shape")
END BLOCK

! Test 3: only n gives an n x n matrix
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL RANDOM_NUMBER(obj, n=4_I4B)
  CALL OK(ALL(Shape(obj) .EQ. [4, 4]), "RANDOM_NUMBER: n x n shape")
END BLOCK

! Test 4: without m and n the shape is kept
BLOCK
  TYPE(RealMatrix_) :: obj
  CALL Initiate(obj, [2_I4B, 5_I4B])
  CALL RANDOM_NUMBER(obj)
  CALL OK(ALL(Shape(obj) .EQ. [2, 5]), "RANDOM_NUMBER: shape is kept")
  CALL OK(ALL(obj%val .GE. 0.0_DFP .AND. obj%val .LT. 1.0_DFP), &
          "RANDOM_NUMBER: values in [0, 1) for kept shape")
END BLOCK

END PROGRAM main

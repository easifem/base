!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Initiate a KeyValue_ with a real scalar, vector or matrix

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE KeyValue_Method, ONLY: Initiate
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: real scalar with a character key
! The scalar is stored in Value(1,1), DataType is 0 (real rank 0)
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key="E", Value=2.5_DFP)
  CALL OK(obj .EQ. "E", "real rank 0, char key: key")
  CALL OK(obj%DataType .EQ. 0, "real rank 0, char key: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [1, 1]), &
          "real rank 0, char key: shape")
  CALL OK(ABS(obj%VALUE(1, 1) - 2.5_DFP) .LT. tol, &
          "real rank 0, char key: value")
END BLOCK

! Test 2: real scalar with a String key
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key=String("nu"), Value=0.3_DFP)
  CALL OK(obj .EQ. "nu", "real rank 0, String key: key")
  CALL OK(obj%DataType .EQ. 0, "real rank 0, String key: DataType")
  CALL OK(ABS(obj%VALUE(1, 1) - 0.3_DFP) .LT. tol, &
          "real rank 0, String key: value")
END BLOCK

! Test 3: real vector, stored as one column; DataType is 1
BLOCK
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: vec(3)

  vec = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL Initiate(obj, Key="v", Value=vec)
  CALL OK(obj%DataType .EQ. 1, "real rank 1, char key: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [3, 1]), &
          "real rank 1, char key: shape")
  CALL OK(ALL(ABS(obj%VALUE(:, 1) - vec) .LT. tol), &
          "real rank 1, char key: value")

  CALL Initiate(obj, Key=String("w"), Value=2.0_DFP * vec)
  CALL OK(obj .EQ. "w", "real rank 1, String key: key")
  CALL OK(ALL(ABS(obj%VALUE(:, 1) - 2.0_DFP * vec) .LT. tol), &
          "real rank 1, String key: value")
END BLOCK

! Test 4: real matrix, stored as it is; DataType is 2
BLOCK
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: mat(2, 3)

  mat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, &
                 6.0_DFP], [2, 3])
  CALL Initiate(obj, Key="m", Value=mat)
  CALL OK(obj%DataType .EQ. 2, "real rank 2, char key: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [2, 3]), &
          "real rank 2, char key: shape")
  CALL OK(ALL(ABS(obj%VALUE - mat) .LT. tol), &
          "real rank 2, char key: value")

  CALL Initiate(obj, Key=String("m2"), Value=TRANSPOSE(mat))
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [3, 2]), &
          "real rank 2, String key: shape")
  CALL OK(ALL(ABS(obj%VALUE - TRANSPOSE(mat)) .LT. tol), &
          "real rank 2, String key: value")
END BLOCK

END PROGRAM main

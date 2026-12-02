!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: KeyValue function that returns a new KeyValue_

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: KeyValue
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: real scalar, character and String keys
BLOCK
  TYPE(KeyValue_) :: obj

  obj = KeyValue("E", 1.0_DFP)
  CALL OK(obj .EQ. "E", "real rank 0, char key: key")
  CALL OK(obj%DataType .EQ. 0, "real rank 0, char key: DataType")
  CALL OK(ABS(obj%VALUE(1, 1) - 1.0_DFP) .LT. tol, &
          "real rank 0, char key: value")

  obj = KeyValue(String("nu"), 0.25_DFP)
  CALL OK(obj .EQ. "nu", "real rank 0, String key: key")
  CALL OK(ABS(obj%VALUE(1, 1) - 0.25_DFP) .LT. tol, &
          "real rank 0, String key: value")
END BLOCK

! Test 2: real vector and matrix
BLOCK
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: mat(2, 2)

  obj = KeyValue("v", [1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(obj%DataType .EQ. 1, "real rank 1, char key: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [3, 1]), &
          "real rank 1, char key: shape")

  obj = KeyValue(String("v"), [4.0_DFP, 5.0_DFP])
  CALL OK(ALL(ABS(obj%VALUE(:, 1) - [4.0_DFP, 5.0_DFP]) .LT. tol), &
          "real rank 1, String key: value")

  mat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  obj = KeyValue("m", mat)
  CALL OK(obj%DataType .EQ. 2, "real rank 2, char key: DataType")
  CALL OK(ALL(ABS(obj%VALUE - mat) .LT. tol), &
          "real rank 2, char key: value")

  obj = KeyValue(String("m"), 3.0_DFP * mat)
  CALL OK(ALL(ABS(obj%VALUE - 3.0_DFP * mat) .LT. tol), &
          "real rank 2, String key: value")
END BLOCK

! Test 3: integer scalar, vector and matrix
BLOCK
  TYPE(KeyValue_) :: obj

  obj = KeyValue("n", 4_I4B)
  CALL OK(obj%DataType .EQ. 3, "int rank 0, char key: DataType")
  CALL OK(ABS(obj%VALUE(1, 1) - 4.0_DFP) .LT. tol, &
          "int rank 0, char key: value")

  obj = KeyValue(String("n"), 5_I4B)
  CALL OK(ABS(obj%VALUE(1, 1) - 5.0_DFP) .LT. tol, &
          "int rank 0, String key: value")

  obj = KeyValue("iv", [1_I4B, 2_I4B])
  CALL OK(obj%DataType .EQ. 4, "int rank 1, char key: DataType")

  obj = KeyValue(String("iv"), [1_I4B, 2_I4B, 3_I4B])
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [3, 1]), &
          "int rank 1, String key: shape")

  obj = KeyValue("im", RESHAPE([1_I4B, 2_I4B, 3_I4B, 4_I4B], [2, 2]))
  CALL OK(obj%DataType .EQ. 5, "int rank 2, char key: DataType")

  obj = KeyValue(String("im"), RESHAPE([1_I4B, 2_I4B], [1, 2]))
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [1, 2]), &
          "int rank 2, String key: shape")
END BLOCK

! Test 4: the scalar versions are elemental
BLOCK
  TYPE(KeyValue_) :: obj(2)

  obj = KeyValue(["a", "b"], [1.0_DFP, 2.0_DFP])
  CALL OK(obj(1) .EQ. "a", "elemental: key of entry 1")
  CALL OK(obj(2) .EQ. "b", "elemental: key of entry 2")
  CALL OK(ABS(obj(2)%VALUE(1, 1) - 2.0_DFP) .LT. tol, &
          "elemental: value of entry 2")
END BLOCK

END PROGRAM main

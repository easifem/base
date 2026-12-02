!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: SetValue, SetKey and assignment into a KeyValue_

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: ASSIGNMENT(=)
USE KeyValue_Method, ONLY: Initiate
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE KeyValue_Method, ONLY: SetKey
USE KeyValue_Method, ONLY: SetValue
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: SetValue with real values keeps the key
BLOCK
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: mat(2, 2)

  CALL Initiate(obj, Key="E", Value=1.0_DFP)

  CALL SetValue(obj, 3.0_DFP)
  CALL OK(obj .EQ. "E", "real scalar: key kept")
  CALL OK(obj%DataType .EQ. 0, "real scalar: DataType")
  CALL OK(ABS(obj%VALUE(1, 1) - 3.0_DFP) .LT. tol, "real scalar: value")

  CALL SetValue(obj, [1.0_DFP, 2.0_DFP])
  CALL OK(obj .EQ. "E", "real vector: key kept")
  CALL OK(obj%DataType .EQ. 1, "real vector: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [2, 1]), "real vector: shape")

  mat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL SetValue(obj, mat)
  CALL OK(obj%DataType .EQ. 2, "real matrix: DataType")
  CALL OK(ALL(ABS(obj%VALUE - mat) .LT. tol), "real matrix: value")
END BLOCK

! Test 2: assignment with integer values
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key="n", Value=1_I4B)

  obj = 9_I4B
  CALL OK(obj .EQ. "n", "int scalar: key kept")
  CALL OK(obj%DataType .EQ. 3, "int scalar: DataType")
  CALL OK(ABS(obj%VALUE(1, 1) - 9.0_DFP) .LT. tol, "int scalar: value")

  obj = [1_I4B, 2_I4B, 3_I4B]
  CALL OK(obj%DataType .EQ. 4, "int vector: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [3, 1]), "int vector: shape")

  obj = RESHAPE([1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B, 6_I4B], [3, 2])
  CALL OK(obj%DataType .EQ. 5, "int matrix: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [3, 2]), "int matrix: shape")
END BLOCK

! Test 3: assignment with real values
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key="x", Value=0.0_DFP)
  obj = 2.0_DFP
  CALL OK(ABS(obj%VALUE(1, 1) - 2.0_DFP) .LT. tol, &
          "real scalar by assignment: value")
  obj = [5.0_DFP, 6.0_DFP]
  CALL OK(ALL(ABS(obj%VALUE(:, 1) - [5.0_DFP, 6.0_DFP]) .LT. tol), &
          "real vector by assignment: value")
END BLOCK

! Test 4: SetKey and assignment of a key keep the value
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key="old", Value=4.0_DFP)

  CALL SetKey(obj, "new")
  CALL OK(obj .EQ. "new", "SetKey char: key")
  CALL OK(ABS(obj%VALUE(1, 1) - 4.0_DFP) .LT. tol, &
          "SetKey char: value kept")

  CALL SetKey(obj, String("other"))
  CALL OK(obj .EQ. "other", "SetKey String: key")

  obj = "hello"
  CALL OK(obj .EQ. "hello", "key by assignment, char")

  obj = String("world")
  CALL OK(obj .EQ. "world", "key by assignment, String")
  CALL OK(ABS(obj%VALUE(1, 1) - 4.0_DFP) .LT. tol, &
          "key by assignment: value kept")
END BLOCK

END PROGRAM main

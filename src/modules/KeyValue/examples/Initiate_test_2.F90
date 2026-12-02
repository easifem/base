!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Initiate a KeyValue_ with integer values, or copy another one

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: Initiate
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: integer scalar; stored as a real in Value(1,1), DataType is 3
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key="n", Value=7_I4B)
  CALL OK(obj .EQ. "n", "int rank 0, char key: key")
  CALL OK(obj%DataType .EQ. 3, "int rank 0, char key: DataType")
  CALL OK(ABS(obj%VALUE(1, 1) - 7.0_DFP) .LT. tol, &
          "int rank 0, char key: value")

  CALL Initiate(obj, Key=String("k"), Value=-2_I4B)
  CALL OK(obj .EQ. "k", "int rank 0, String key: key")
  CALL OK(ABS(obj%VALUE(1, 1) + 2.0_DFP) .LT. tol, &
          "int rank 0, String key: value")
END BLOCK

! Test 2: integer vector, stored as one real column; DataType is 4
BLOCK
  TYPE(KeyValue_) :: obj

  CALL Initiate(obj, Key="iv", Value=[1_I4B, 2_I4B, 3_I4B, 4_I4B])
  CALL OK(obj%DataType .EQ. 4, "int rank 1, char key: DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [4, 1]), &
          "int rank 1, char key: shape")
  CALL OK(ALL(ABS(obj%VALUE(:, 1) - [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                                      4.0_DFP]) .LT. tol), &
          "int rank 1, char key: value")

  CALL Initiate(obj, Key=String("iw"), Value=[5_I4B, 6_I4B])
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. [2, 1]), &
          "int rank 1, String key: shape")
END BLOCK

! Test 3: integer matrix; DataType is 5
BLOCK
  TYPE(KeyValue_) :: obj
  INTEGER(I4B) :: mat(2, 2)

  mat = RESHAPE([1, 2, 3, 4], [2, 2])
  CALL Initiate(obj, Key="im", Value=mat)
  CALL OK(obj%DataType .EQ. 5, "int rank 2, char key: DataType")
  CALL OK(ALL(ABS(obj%VALUE - REAL(mat, DFP)) .LT. tol), &
          "int rank 2, char key: value")

  CALL Initiate(obj, Key=String("im2"), Value=2 * mat)
  CALL OK(ALL(ABS(obj%VALUE - REAL(2 * mat, DFP)) .LT. tol), &
          "int rank 2, String key: value")
END BLOCK

! Test 4: copy key, DataType and value from another KeyValue_
BLOCK
  TYPE(KeyValue_) :: obj, obj2

  CALL Initiate(obj2, Key="v", Value=[1.0_DFP, 2.0_DFP])
  CALL Initiate(obj, obj2)
  CALL OK(obj .EQ. "v", "copy: key")
  CALL OK(obj%DataType .EQ. obj2%DataType, "copy: DataType")
  CALL OK(ALL(ABS(obj%VALUE - obj2%VALUE) .LT. tol), "copy: value")
END BLOCK

END PROGRAM main

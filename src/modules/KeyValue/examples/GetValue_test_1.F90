!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: GetValue, GetKey and assignment out of a KeyValue_

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: ASSIGNMENT(=)
USE KeyValue_Method, ONLY: GetKey
USE KeyValue_Method, ONLY: GetValue
USE KeyValue_Method, ONLY: Initiate
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: real scalar, vector and matrix with GetValue
BLOCK
  TYPE(KeyValue_) :: obj
  REAL(DFP) :: x, mat(2, 3)
  REAL(DFP), ALLOCATABLE :: vec(:), mat2(:, :)

  CALL Initiate(obj, Key="x", Value=1.5_DFP)
  CALL GetValue(x, obj)
  CALL OK(ABS(x - 1.5_DFP) .LT. tol, "real scalar")

  CALL Initiate(obj, Key="v", Value=[1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL GetValue(vec, obj)
  CALL OK(SIZE(vec) .EQ. 3, "real vector: size")
  CALL OK(ALL(ABS(vec - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real vector: value")

  mat = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, &
                 6.0_DFP], [2, 3])
  CALL Initiate(obj, Key="m", Value=mat)
  CALL GetValue(mat2, obj)
  CALL OK(ALL(SHAPE(mat2) .EQ. [2, 3]), "real matrix: shape")
  CALL OK(ALL(ABS(mat2 - mat) .LT. tol), "real matrix: value")
END BLOCK

! Test 2: integer scalar, vector and matrix by assignment
BLOCK
  TYPE(KeyValue_) :: obj
  INTEGER(I4B) :: n
  INTEGER(I4B), ALLOCATABLE :: ivec(:), imat(:, :)

  CALL Initiate(obj, Key="n", Value=7_I4B)
  n = obj
  CALL OK(n .EQ. 7, "int scalar")

  CALL Initiate(obj, Key="iv", Value=[4_I4B, 5_I4B])
  ivec = obj
  CALL OK(ALL(ivec .EQ. [4, 5]), "int vector")

  CALL Initiate(obj, Key="im", Value=RESHAPE([1, 2, 3, 4], [2, 2]))
  imat = obj
  CALL OK(ALL(imat .EQ. RESHAPE([1, 2, 3, 4], [2, 2])), "int matrix")
END BLOCK

! Test 3: GetKey into a character variable and into a String
BLOCK
  TYPE(KeyValue_) :: obj
  CHARACTER(10) :: key
  TYPE(String) :: skey

  CALL Initiate(obj, Key="E", Value=1.0_DFP)

  CALL GetKey(key, obj)
  CALL OK(TRIM(key) .EQ. "E", "GetKey char")

  CALL GetKey(skey, obj)
  CALL OK(skey%chars() .EQ. "E", "GetKey String")

  key = ""
  key = obj
  CALL OK(TRIM(key) .EQ. "E", "key by assignment")
END BLOCK

END PROGRAM main

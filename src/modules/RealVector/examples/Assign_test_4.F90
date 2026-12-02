!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing obj = val(:) for an integer array
!
! `obj = val` converts the integer array `val` to real values and
! copies them into `obj`. The total dimension of `obj` is set to 1.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: GetTotalDimension
USE RealVector_Method, ONLY: SetTotalDimension
USE RealVector_Method, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: integers are converted to reals
BLOCK
  TYPE(RealVector_) :: obj
  obj = [1_I4B, -2_I4B, 30_I4B]
  CALL OK(SIZE(obj) .EQ. 3, "obj = int: size")
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, -2.0_DFP, 30.0_DFP]) .LT. tol), &
          "obj = int: values")
END BLOCK

! Test 2: a larger obj is shrunk to the size of val
BLOCK
  TYPE(RealVector_) :: obj
  obj = [9_I4B, 9_I4B, 9_I4B, 9_I4B]
  obj = [5_I4B, 6_I4B]
  CALL OK(SIZE(obj) .EQ. 2, "obj = int: larger obj, size")
  CALL OK(ALL(ABS(obj%val - [5.0_DFP, 6.0_DFP]) .LT. tol), &
          "obj = int: larger obj, values")
END BLOCK

! Test 3: the total dimension of obj is set to 1
BLOCK
  TYPE(RealVector_) :: obj
  CALL SetTotalDimension(obj, 3_I4B)
  obj = [1_I4B, 2_I4B]
  CALL OK(GetTotalDimension(obj) .EQ. 1, "obj = int: tDimension")
END BLOCK

! Test 4: a zero-size val gives an empty obj
BLOCK
  TYPE(RealVector_) :: obj
  INTEGER(I4B) :: none(0)
  obj = [1_I4B, 2_I4B]
  obj = none
  CALL OK(SIZE(obj) .EQ. 0, "obj = int: zero-size, size")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing obj = val(:) for a real array
!
! `obj = val` copies the real array `val` into `obj`. The size of `obj`
! becomes the size of `val`, and the total dimension of `obj` is set
! to 1.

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

! Test 1: copy a real array into an empty obj
BLOCK
  TYPE(RealVector_) :: obj
  obj = [1.5_DFP, -2.0_DFP, 3.25_DFP]
  CALL OK(SIZE(obj) .EQ. 3, "obj = val: size")
  CALL OK(ALL(ABS(obj%val - [1.5_DFP, -2.0_DFP, 3.25_DFP]) .LT. tol), &
          "obj = val: values")
END BLOCK

! Test 2: a larger obj is shrunk to the size of val
BLOCK
  TYPE(RealVector_) :: obj
  obj = [9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP]
  obj = [1.0_DFP]
  CALL OK(SIZE(obj) .EQ. 1, "obj = val: larger obj, size")
  CALL OK(ABS(obj%val(1) - 1.0_DFP) .LT. tol, &
          "obj = val: larger obj, value")
END BLOCK

! Test 3: the total dimension of obj is set to 1
BLOCK
  TYPE(RealVector_) :: obj
  CALL SetTotalDimension(obj, 3_I4B)
  obj = [1.0_DFP, 2.0_DFP]
  CALL OK(GetTotalDimension(obj) .EQ. 1, "obj = val: tDimension")
END BLOCK

! Test 4: a zero-size val gives an empty obj
BLOCK
  TYPE(RealVector_) :: obj
  REAL(DFP) :: none(0)
  obj = [1.0_DFP, 2.0_DFP]
  obj = none
  CALL OK(SIZE(obj) .EQ. 0, "obj = val: zero-size, size")
END BLOCK

END PROGRAM main

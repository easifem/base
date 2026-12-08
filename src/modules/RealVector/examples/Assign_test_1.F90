!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing obj1 = obj2 for two RealVector_ objects
!
! `obj1 = obj2` copies the values of `obj2` into `obj1`. The size of
! `obj1` becomes the size of `obj2`, and `obj1` takes the total
! dimension of `obj2`.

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

! Test 1: copy into an empty obj1
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj2%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  obj1 = obj2
  CALL OK(SIZE(obj1) .EQ. 3, "obj1 = obj2: empty obj1, size")
  CALL OK(ALL(ABS(obj1%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "obj1 = obj2: empty obj1, values")
END BLOCK

! Test 2: a larger obj1 is shrunk to the size of obj2
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj1%val = [9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP, 9.0_DFP]
  obj2%val = [4.0_DFP, 5.0_DFP]
  obj1 = obj2
  CALL OK(SIZE(obj1) .EQ. 2, "obj1 = obj2: larger obj1, size")
  CALL OK(ALL(ABS(obj1%val - [4.0_DFP, 5.0_DFP]) .LT. tol), &
          "obj1 = obj2: larger obj1, values")
END BLOCK

! Test 3: a smaller obj1 is grown to the size of obj2
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj1%val = [9.0_DFP]
  obj2%val = [4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
  obj1 = obj2
  CALL OK(SIZE(obj1) .EQ. 4, "obj1 = obj2: smaller obj1, size")
  CALL OK(ALL(ABS(obj1%val - obj2%val) .LT. tol), &
          "obj1 = obj2: smaller obj1, values")
END BLOCK

! Test 4: obj1 takes the total dimension 1 of obj2
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj2%val = [1.0_DFP, 2.0_DFP]
  CALL SetTotalDimension(obj1, 3_I4B)
  obj1 = obj2
  CALL OK(GetTotalDimension(obj1) .EQ. 1, "obj1 = obj2: tDimension")
END BLOCK

! Test 5: obj2 with zero entries gives an empty obj1
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  ALLOCATE (obj2%val(0))
  obj1%val = [1.0_DFP, 2.0_DFP]
  obj1 = obj2
  CALL OK(ALLOCATED(obj1%val), "obj1 = obj2: zero-size, allocated")
  CALL OK(SIZE(obj1) .EQ. 0, "obj1 = obj2: zero-size, size")
END BLOCK

! Test 6: obj2 is not changed
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj2%val = [1.0_DFP, 2.0_DFP]
  obj1 = obj2
  obj1%val(1) = 7.0_DFP
  CALL OK(ABS(obj2%val(1) - 1.0_DFP) .LT. tol, &
          "obj1 = obj2: deep copy")
END BLOCK

END PROGRAM main

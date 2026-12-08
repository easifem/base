!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Reciprocal, obj1 = 1 / obj2 entry by entry
!
! Here obj1 is already allocated with the right size. With
! check_divide_by_zero = .TRUE., the entries of obj1 where obj2 is zero
! are left unchanged.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: RealVector
USE RealVector_Method, ONLY: Reciprocal
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: reciprocal without the zero check
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj1 = RealVector(3_I4B)
  obj2 = RealVector([2.0_DFP, -4.0_DFP, 0.5_DFP])
  CALL Reciprocal(obj1, obj2)
  CALL OK(ALL(ABS(obj1%val - [0.5_DFP, -0.25_DFP, 2.0_DFP]) .LT. tol), &
          "Reciprocal: values")
END BLOCK

! Test 2: zero check skips entries where obj2 is zero
BLOCK
  TYPE(RealVector_) :: obj1, obj2
  obj1 = RealVector([7.0_DFP, 7.0_DFP])
  obj2 = RealVector([0.0_DFP, 4.0_DFP])
  CALL Reciprocal(obj1, obj2, check_divide_by_zero=.TRUE.)
  CALL OK(ABS(obj1%val(1) - 7.0_DFP) .LT. tol, "Reciprocal: skipped")
  CALL OK(ABS(obj1%val(2) - 0.25_DFP) .LT. tol, "Reciprocal: entry 2")
END BLOCK

END PROGRAM main

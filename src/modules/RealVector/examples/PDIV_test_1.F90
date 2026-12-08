!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing PDIV, obj = obj1 / obj2 entry by entry
!
! Here obj is already allocated with the right size. With
! check_divide_by_zero = .TRUE., the entries of obj where obj2 is zero
! are left unchanged.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: PDIV
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: division without the zero check
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj = RealVector(3_I4B)
  obj1 = RealVector([1.0_DFP, -4.0_DFP, 9.0_DFP])
  obj2 = RealVector([2.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL PDIV(obj, obj1, obj2)
  CALL OK(ALL(ABS(obj%val - [0.5_DFP, -2.0_DFP, 3.0_DFP]) .LT. tol), &
          "PDIV: values")
END BLOCK

! Test 2: zero check skips entries where obj2 is zero
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj = RealVector([-1.0_DFP, -1.0_DFP, -1.0_DFP])
  obj1 = RealVector([1.0_DFP, 2.0_DFP, 3.0_DFP])
  obj2 = RealVector([2.0_DFP, 0.0_DFP, 1.0_DFP])
  CALL PDIV(obj, obj1, obj2, check_divide_by_zero=.TRUE.)
  CALL OK(ABS(obj%val(1) - 0.5_DFP) .LT. tol, "PDIV: check, entry 1")
  CALL OK(ABS(obj%val(2) + 1.0_DFP) .LT. tol, "PDIV: check, skipped")
  CALL OK(ABS(obj%val(3) - 3.0_DFP) .LT. tol, "PDIV: check, entry 3")
END BLOCK

END PROGRAM main

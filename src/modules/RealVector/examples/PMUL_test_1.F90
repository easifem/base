!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing PMUL, obj = obj1 * obj2 entry by entry
!
! PMUL does not allocate obj. Allocate obj with the size of obj1 and
! obj2 before the call.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: PMUL
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: product of two vectors
BLOCK
  TYPE(RealVector_) :: obj, obj1, obj2
  obj = RealVector(3_I4B)
  obj1 = RealVector([1.0_DFP, -2.0_DFP, 3.0_DFP])
  obj2 = RealVector([4.0_DFP, 5.0_DFP, 0.0_DFP])
  CALL PMUL(obj, obj1, obj2)
  CALL OK(ALL(ABS(obj%val - [4.0_DFP, -10.0_DFP, 0.0_DFP]) .LT. tol), &
          "PMUL: values")
END BLOCK

! Test 2: obj can be the same data as obj1 (square in place)
BLOCK
  TYPE(RealVector_) :: obj, obj1
  obj1 = RealVector([2.0_DFP, 3.0_DFP])
  obj = obj1
  CALL PMUL(obj, obj1, obj1)
  CALL OK(ALL(ABS(obj%val - [4.0_DFP, 9.0_DFP]) .LT. tol), &
          "PMUL: square")
END BLOCK

END PROGRAM main

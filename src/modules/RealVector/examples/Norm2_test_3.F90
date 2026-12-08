!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing NORM2 for RealVector_ and vectors of RealVector_
!
! NORM2 returns the Euclidean norm. For a vector of RealVector_ it
! is the norm of all entries taken together.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: NORM2
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: NORM2 of [3, -4] is 5
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([3.0_DFP, -4.0_DFP])
  CALL OK(ABS(NORM2(obj) - 5.0_DFP) .LT. tol, "NORM2: scalar")
END BLOCK

! Test 2: NORM2 of a zero vector is 0
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([0.0_DFP, 0.0_DFP])
  CALL OK(ABS(NORM2(obj)) .LT. tol, "NORM2: zero")
END BLOCK

! Test 3: NORM2 of a vector of RealVector_ uses all entries
BLOCK
  TYPE(RealVector_) :: obj(2)
  obj(1) = RealVector([1.0_DFP, 2.0_DFP])
  obj(2) = RealVector([2.0_DFP, 4.0_DFP])
  CALL OK(ABS(NORM2(obj) - 5.0_DFP) .LT. tol, "NORM2: vector")
END BLOCK

END PROGRAM main

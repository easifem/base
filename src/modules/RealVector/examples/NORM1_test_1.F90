!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing NORM1 of a RealVector_
!
! NORM1 returns the sum of the absolute values of the entries.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: NORM1
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: NORM1 of [1, -2, 3, -4] is 10
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([1.0_DFP, -2.0_DFP, 3.0_DFP, -4.0_DFP])
  CALL OK(ABS(NORM1(obj) - 10.0_DFP) .LT. tol, "NORM1: values")
END BLOCK

! Test 2: NORM1 of a zero vector is 0
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([0.0_DFP, 0.0_DFP])
  CALL OK(ABS(NORM1(obj)) .LT. tol, "NORM1: zero")
END BLOCK

END PROGRAM main

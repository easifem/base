!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing ASUM of a vector of RealVector_ starts from zero
!
! The result of ASUM for a vector of RealVector_ must not depend on the
! value its result variable held before the call.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASUM
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: ASUM of an empty vector of RealVector_ is zero
BLOCK
  TYPE(RealVector_) :: obj(0)
  CALL OK(ABS(ASUM(obj)) .LT. tol, "ASUM: empty vector")
END BLOCK

! Test 2: repeated calls in one expression give the exact sum
BLOCK
  TYPE(RealVector_) :: obj(2)
  REAL(DFP) :: ans
  obj(1) = RealVector([1.0_DFP, -2.0_DFP])
  obj(2) = RealVector([-3.0_DFP, 4.0_DFP])
  ans = ASUM(obj) + ASUM(obj) + ASUM(obj)
  CALL OK(ABS(ans - 30.0_DFP) .LT. tol, "ASUM: vector, three calls")
END BLOCK

END PROGRAM main

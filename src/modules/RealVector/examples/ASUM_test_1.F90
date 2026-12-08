!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing ASUM for a RealVector_ and a vector of RealVector_
!
! ASUM returns the sum of the absolute values of the entries.
! For a vector of RealVector_ it adds the sums of all entries.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: ASUM
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: ASUM of one RealVector_ with negative entries
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([1.0_DFP, -2.0_DFP, 3.0_DFP])
  CALL OK(ABS(ASUM(obj) - 6.0_DFP) .LT. tol, "ASUM: scalar")
END BLOCK

! Test 2: ASUM of an empty RealVector_ is zero
BLOCK
  TYPE(RealVector_) :: obj
  REAL(DFP) :: none(0)
  obj = RealVector(none)
  CALL OK(ABS(ASUM(obj)) .LT. tol, "ASUM: empty scalar")
END BLOCK

! Test 3: ASUM of a vector of RealVector_ sums all entries
BLOCK
  TYPE(RealVector_) :: obj(2)
  obj(1) = RealVector([1.0_DFP, -2.0_DFP])
  obj(2) = RealVector([-3.0_DFP, 4.0_DFP, 5.0_DFP])
  CALL OK(ABS(ASUM(obj) - 15.0_DFP) .LT. tol, "ASUM: vector")
END BLOCK

! Test 4: ASUM of a vector gives the same value when called twice
BLOCK
  TYPE(RealVector_) :: obj(2)
  REAL(DFP) :: a1, a2
  obj(1) = RealVector([1.0_DFP])
  obj(2) = RealVector([-1.0_DFP])
  a1 = ASUM(obj)
  a2 = ASUM(obj)
  CALL OK(ABS(a1 - 2.0_DFP) .LT. tol, "ASUM: vector, first call")
  CALL OK(ABS(a2 - 2.0_DFP) .LT. tol, "ASUM: vector, second call")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing NORMi, the infinity norm of a RealVector_
!
! NORMi returns the largest absolute value of the entries.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: NORMi
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the largest entry in absolute value is negative
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([1.0_DFP, -7.0_DFP, 3.0_DFP])
  CALL OK(ABS(NORMi(obj) - 7.0_DFP) .LT. tol, "NORMi: negative max")
END BLOCK

! Test 2: the largest entry in absolute value is positive
BLOCK
  TYPE(RealVector_) :: obj
  obj = RealVector([-1.0_DFP, 2.0_DFP, 5.0_DFP])
  CALL OK(ABS(NORMi(obj) - 5.0_DFP) .LT. tol, "NORMi: positive max")
END BLOCK

END PROGRAM main

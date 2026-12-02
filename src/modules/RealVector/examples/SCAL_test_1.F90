!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing SCAL, X = A * X, for RealVector_
!
! SCAL multiplies every entry by the scalar A. For a vector of
! RealVector_, all entries use the same A.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: RealVector
USE RealVector_Method, ONLY: SCAL
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: one RealVector_
BLOCK
  TYPE(RealVector_) :: x
  x = RealVector([1.0_DFP, -2.0_DFP, 3.0_DFP])
  CALL SCAL(X=x, A=2.0_DFP)
  CALL OK(ALL(ABS(x%val - [2.0_DFP, -4.0_DFP, 6.0_DFP]) .LT. tol), &
          "SCAL: scalar")
END BLOCK

! Test 2: A = 0 gives a zero vector
BLOCK
  TYPE(RealVector_) :: x
  x = RealVector([1.0_DFP, -2.0_DFP])
  CALL SCAL(X=x, A=0.0_DFP)
  CALL OK(ALL(ABS(x%val) .LT. tol), "SCAL: A = 0")
END BLOCK

! Test 3: a vector of RealVector_
BLOCK
  TYPE(RealVector_) :: x(2)
  x(1) = RealVector([1.0_DFP, 2.0_DFP])
  x(2) = RealVector([4.0_DFP])
  CALL SCAL(X=x, A=-0.5_DFP)
  CALL OK(ALL(ABS(x(1)%val - [-0.5_DFP, -1.0_DFP]) .LT. tol), &
          "SCAL: vector, entry 1")
  CALL OK(ABS(x(2)%val(1) + 2.0_DFP) .LT. tol, "SCAL: vector, entry 2")
END BLOCK

END PROGRAM main

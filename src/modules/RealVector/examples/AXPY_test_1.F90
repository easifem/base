!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing AXPY, Y = Y + A * X, for RealVector_
!
! X can be a RealVector_ or a Fortran array. For vectors of
! RealVector_, A holds one scalar for each entry.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: AXPY
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: X and Y are RealVector_
BLOCK
  TYPE(RealVector_) :: x, y
  x = RealVector([1.0_DFP, 2.0_DFP, 3.0_DFP])
  y = RealVector([1.0_DFP, 1.0_DFP, 1.0_DFP])
  CALL AXPY(X=x, Y=y, A=2.0_DFP)
  CALL OK(ALL(ABS(y%val - [3.0_DFP, 5.0_DFP, 7.0_DFP]) .LT. tol), &
          "AXPY: RealVector_ X")
  CALL OK(ALL(ABS(x%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "AXPY: X is unchanged")
END BLOCK

! Test 2: X is a Fortran array, A is negative
BLOCK
  TYPE(RealVector_) :: y
  y = RealVector([1.0_DFP, 2.0_DFP])
  CALL AXPY(X=[1.0_DFP, 1.0_DFP], Y=y, A=-1.0_DFP)
  CALL OK(ALL(ABS(y%val - [0.0_DFP, 1.0_DFP]) .LT. tol), &
          "AXPY: array X")
END BLOCK

! Test 3: vectors of RealVector_ with one A for each entry
BLOCK
  TYPE(RealVector_) :: x(2), y(2)
  x(1) = RealVector([1.0_DFP, 1.0_DFP])
  x(2) = RealVector([2.0_DFP])
  y(1) = RealVector([0.0_DFP, 1.0_DFP])
  y(2) = RealVector([1.0_DFP])
  CALL AXPY(X=x, Y=y, A=[3.0_DFP, 0.5_DFP])
  CALL OK(ALL(ABS(y(1)%val - [3.0_DFP, 4.0_DFP]) .LT. tol), &
          "AXPY: vector, entry 1")
  CALL OK(ABS(y(2)%val(1) - 2.0_DFP) .LT. tol, "AXPY: vector, entry 2")
END BLOCK

END PROGRAM main

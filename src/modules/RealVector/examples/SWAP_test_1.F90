!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing SWAP for RealVector_
!
! SWAP(X, Y) exchanges the entries of X and Y. X and Y must have the
! same size.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: RealVector
USE RealVector_Method, ONLY: SWAP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: two RealVector_
BLOCK
  TYPE(RealVector_) :: x, y
  x = RealVector([1.0_DFP, 2.0_DFP])
  y = RealVector([3.0_DFP, 4.0_DFP])
  CALL SWAP(X=x, Y=y)
  CALL OK(ALL(x%val .EQ. [3.0_DFP, 4.0_DFP]), "SWAP: scalar, x")
  CALL OK(ALL(y%val .EQ. [1.0_DFP, 2.0_DFP]), "SWAP: scalar, y")
END BLOCK

! Test 2: two vectors of RealVector_
BLOCK
  TYPE(RealVector_) :: x(2), y(2)
  x(1) = RealVector([1.0_DFP])
  x(2) = RealVector([2.0_DFP, 3.0_DFP])
  y(1) = RealVector([4.0_DFP])
  y(2) = RealVector([5.0_DFP, 6.0_DFP])
  CALL SWAP(X=x, Y=y)
  CALL OK(ALL(x(1)%val .EQ. [4.0_DFP]), "SWAP: vector, x(1)")
  CALL OK(ALL(x(2)%val .EQ. [5.0_DFP, 6.0_DFP]), "SWAP: vector, x(2)")
  CALL OK(ALL(y(1)%val .EQ. [1.0_DFP]), "SWAP: vector, y(1)")
  CALL OK(ALL(y(2)%val .EQ. [2.0_DFP, 3.0_DFP]), "SWAP: vector, y(2)")
END BLOCK

! Test 3: a RealVector_ and a Fortran array
BLOCK
  TYPE(RealVector_) :: x
  REAL(DFP) :: y(3)
  x = RealVector([1.0_DFP, 2.0_DFP, 3.0_DFP])
  y = [7.0_DFP, 8.0_DFP, 9.0_DFP]
  CALL SWAP(X=x, Y=y)
  CALL OK(ALL(x%val .EQ. [7.0_DFP, 8.0_DFP, 9.0_DFP]), "SWAP: array, x")
  CALL OK(ALL(y .EQ. [1.0_DFP, 2.0_DFP, 3.0_DFP]), "SWAP: array, y")
END BLOCK

END PROGRAM main

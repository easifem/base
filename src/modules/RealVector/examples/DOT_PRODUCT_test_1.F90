!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing DOT_PRODUCT for RealVector_
!
! DOT_PRODUCT is extended to RealVector_, to a RealVector_ and a
! Fortran array, and to vectors of RealVector_.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: DOT_PRODUCT
USE RealVector_Method, ONLY: RealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: two RealVector_
BLOCK
  TYPE(RealVector_) :: a, b
  a = RealVector([1.0_DFP, 2.0_DFP, 3.0_DFP])
  b = RealVector([4.0_DFP, -5.0_DFP, 6.0_DFP])
  CALL OK(ABS(DOT_PRODUCT(a, b) - 12.0_DFP) .LT. tol, &
          "DOT_PRODUCT: scalar, scalar")
END BLOCK

! Test 2: a RealVector_ and a Fortran array
BLOCK
  TYPE(RealVector_) :: a
  a = RealVector([1.0_DFP, 2.0_DFP])
  CALL OK(ABS(DOT_PRODUCT(a, [3.0_DFP, 4.0_DFP]) - 11.0_DFP) .LT. tol, &
          "DOT_PRODUCT: scalar, array")
END BLOCK

! Test 3: two vectors of RealVector_, entry by entry
BLOCK
  TYPE(RealVector_) :: a(2), b(2)
  a(1) = RealVector([1.0_DFP, 2.0_DFP])
  a(2) = RealVector([3.0_DFP])
  b(1) = RealVector([1.0_DFP, 1.0_DFP])
  b(2) = RealVector([2.0_DFP])
  CALL OK(ABS(DOT_PRODUCT(a, b) - 9.0_DFP) .LT. tol, &
          "DOT_PRODUCT: vector, vector")
END BLOCK

! Test 4: a vector of RealVector_ and one RealVector_
BLOCK
  TYPE(RealVector_) :: a(2), b
  a(1) = RealVector([1.0_DFP, 2.0_DFP])
  a(2) = RealVector([3.0_DFP, 4.0_DFP])
  b = RealVector([1.0_DFP, -1.0_DFP])
  CALL OK(ABS(DOT_PRODUCT(a, b) + 2.0_DFP) .LT. tol, &
          "DOT_PRODUCT: vector, scalar")
END BLOCK

! Test 5: one RealVector_ and a vector of RealVector_
BLOCK
  TYPE(RealVector_) :: a, b(2)
  a = RealVector([1.0_DFP, 2.0_DFP])
  b(1) = RealVector([1.0_DFP, 1.0_DFP])
  b(2) = RealVector([0.0_DFP, 2.0_DFP])
  CALL OK(ABS(DOT_PRODUCT(a, b) - 7.0_DFP) .LT. tol, &
          "DOT_PRODUCT: scalar, vector")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing EquidistanceInPoint_Prism
!
! The points inside the cell are the last columns of
! EquidistancePoint_Prism.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistanceInPoint_Prism
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE PrismInterpolationUtility, ONLY: LagrangeInDOF_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: order 2 has no point inside the cell
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistanceInPoint_Prism(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 0]), "order 2: shape is (3, 0)")
END BLOCK

! Test 2: order 3 has two points inside the cell
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: third
  third = 1.0_DFP / 3.0_DFP
  x = EquidistanceInPoint_Prism(order=3_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 2]), "order 3: shape is (3, 2)")
  CALL OK(ALL(ABS(x(:, 1) - [third, third, third]) .LT. tol), &
          "order 3: first point")
  CALL OK(ALL(ABS(x(:, 2) - [third, third, 2.0_DFP * third]) .LT. tol), &
          "order 3: second point")
END BLOCK

! Test 3: order 4, the last columns of EquidistancePoint_Prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)
  INTEGER(I4B) :: n
  x = EquidistanceInPoint_Prism(order=4_I4B)
  y = EquidistancePoint_Prism(order=4_I4B)
  n = LagrangeInDOF_Prism(order=4_I4B)
  CALL OK(SIZE(x, 2) .EQ. n, "order 4: number of points")
  CALL OK(ALL(ABS(x - y(:, SIZE(y, 2) - n + 1:)) .LT. tol), &
          "order 4: last columns of EquidistancePoint_Prism")
END BLOCK

END PROGRAM main

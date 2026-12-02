!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing VandermondeMatrix for shapes, edge cases and evaluation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: entries are increasing powers of x, one row per point
BLOCK
  REAL(DFP) :: x(2), v(2, 4), expected(2, 4)
  x = [2.0_DFP, -3.0_DFP]
  expected(1, :) = [1.0_DFP, 2.0_DFP, 4.0_DFP, 8.0_DFP]
  expected(2, :) = [1.0_DFP, -3.0_DFP, 9.0_DFP, -27.0_DFP]
  v = VandermondeMatrix(order=3_I4B, x=x)
  CALL OK(ALL(ABS(v - expected) .LT. tol), "powers for order 3")
END BLOCK

! Test 2: order 0 has one column of ones
BLOCK
  REAL(DFP) :: x(3)
  x = [-1.0_DFP, 0.0_DFP, 5.0_DFP]
  CALL OK(ALL(SHAPE(VandermondeMatrix(order=0_I4B, x=x)) .EQ. [3, 1]), &
          "shape for order 0")
  CALL OK(ALL(ABS(VandermondeMatrix(order=0_I4B, x=x) - 1.0_DFP) &
              .LT. tol), "ones for order 0")
END BLOCK

! Test 3: number of rows is SIZE(x), number of columns is order + 1
BLOCK
  REAL(DFP) :: x(2)
  x = [0.5_DFP, 1.0_DFP]
  CALL OK(ALL(SHAPE(VandermondeMatrix(order=5_I4B, x=x)) .EQ. [2, 6]), &
          "shape for 2 points and order 5")
END BLOCK

! Test 4: no points gives a matrix without rows
BLOCK
  REAL(DFP) :: x(0)
  CALL OK(ALL(SHAPE(VandermondeMatrix(order=2_I4B, x=x)) .EQ. [0, 3]), &
          "shape for no points")
END BLOCK

! Test 5: a point at zero gives the first unit row
BLOCK
  REAL(DFP) :: x(1), v(1, 4)
  x = 0.0_DFP
  v = VandermondeMatrix(order=3_I4B, x=x)
  CALL OK(ALL(ABS(v(1, :) - [1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]) &
              .LT. tol), "row of x = 0")
END BLOCK

! Test 6: the matrix times the coefficients evaluates a polynomial
BLOCK
  REAL(DFP) :: x(4), c(3), y(4)
  x = [-1.0_DFP, -0.25_DFP, 0.5_DFP, 2.0_DFP]
  c = [3.0_DFP, -2.0_DFP, 0.5_DFP]
  y = MATMUL(VandermondeMatrix(order=2_I4B, x=x), c)
  CALL OK(ALL(ABS(y - (c(1) + c(2) * x + c(3) * x * x)) .LT. tol), &
          "evaluates 3 - 2 x + 0.5 x^2")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing OrthogonalBasisGradient_Triangle at the top vertex of
! the UNIT and BIUNIT triangles

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: OrthogonalBasisGradient_Triangle
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: order = 2, n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-6_DFP

! For order 2 the gradient is linear. The second point is the middle of
! the first and the third, so g(first) = 2 * g(second) - g(third).

! Test 1: UNIT triangle
BLOCK
  REAL(DFP) :: x(2, 3)

  x(:, 1) = [0.0_DFP, 1.0_DFP]
  x(:, 2) = [0.1_DFP, 0.6_DFP]
  x(:, 3) = [0.2_DFP, 0.2_DFP]
  CALL check(x, "UNIT")
END BLOCK

! Test 2: BIUNIT triangle
BLOCK
  REAL(DFP) :: x(2, 3)

  x(:, 1) = [-1.0_DFP, 1.0_DFP]
  x(:, 2) = [-0.8_DFP, 0.2_DFP]
  x(:, 3) = [-0.6_DFP, -0.6_DFP]
  CALL check(x, "BIUNIT")
END BLOCK

CONTAINS

SUBROUTINE check(x, refTriangle)
  REAL(DFP), INTENT(IN) :: x(:, :)
  CHARACTER(*), INTENT(IN) :: refTriangle

  REAL(DFP) :: g(3, n, 2), expected(n, 2)

  g = OrthogonalBasisGradient_Triangle(order=order, xij=x, &
                                       refTriangle=refTriangle)
  expected = 2.0_DFP * g(2, :, :) - g(3, :, :)
  CALL OK(ALL(ABS(g(1, :, :) - expected) .LT. tol), &
          refTriangle//": gradient at the top vertex")
END SUBROUTINE check

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: OrthogonalEvalAll on triangle and tetrahedron

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: biunit triangle, order 1
BLOCK
  REAL(DFP) :: xij(2, 2), x(2), y(2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  x = [-0.5_DFP, 0.1_DFP]
  y = [0.2_DFP, -0.6_DFP]
  xij(1, :) = x
  xij(2, :) = y
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Triangle, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "biunit triangle: shape")
  CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), &
          "biunit triangle: function 1")
  CALL OK(ALL(ABS(ans(:, 2) - 0.5_DFP * (3.0_DFP * y + 1.0_DFP)) &
              .LT. tol), "biunit triangle: function 2")
  CALL OK(ALL(ABS(ans(:, 3) - 0.5_DFP * (1.0_DFP + 2.0_DFP * x + y)) &
              .LT. tol), "biunit triangle: function 3")
END BLOCK

! Test 2: unit triangle, order 1
BLOCK
  REAL(DFP) :: xij(2, 2), x(2), y(2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  x = [0.2_DFP, 0.5_DFP]
  y = [0.3_DFP, 0.1_DFP]
  xij(1, :) = x
  xij(2, :) = y
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Triangle, xij=xij, &
                          domainName="UNIT", basisType=poly%Legendre)
  CALL OK(ALL(ABS(ans(:, 2) - (3.0_DFP * y - 1.0_DFP)) .LT. tol), &
          "unit triangle: function 2")
  CALL OK(ALL(ABS(ans(:, 3) - (2.0_DFP * x + y - 1.0_DFP)) .LT. tol), &
          "unit triangle: function 3")
END BLOCK

! Test 3: biunit tetrahedron, order 1
BLOCK
  REAL(DFP) :: xij(3, 2), x(2), y(2), z(2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  x = [-0.8_DFP, -0.6_DFP]
  y = [-0.5_DFP, -0.7_DFP]
  z = [-0.3_DFP, -0.4_DFP]
  xij(1, :) = x
  xij(2, :) = y
  xij(3, :) = z
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Tetrahedron, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 4]), "tetrahedron: shape")
  CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), &
          "tetrahedron: function 1")
  CALL OK(ALL(ABS(ans(:, 2) - (2.0_DFP * z + 1.0_DFP)) .LT. tol), &
          "tetrahedron: function 2")
  CALL OK(ALL(ABS(ans(:, 3) - (1.0_DFP + 1.5_DFP * y + 0.5_DFP * z)) &
              .LT. tol), "tetrahedron: function 3")
  CALL OK(ALL(ABS(ans(:, 4) - (1.0_DFP + x + 0.5_DFP * (y + z))) &
              .LT. tol), "tetrahedron: function 4")
END BLOCK

END PROGRAM main

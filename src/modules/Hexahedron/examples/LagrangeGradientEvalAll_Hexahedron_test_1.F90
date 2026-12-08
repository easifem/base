!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing LagrangeGradientEvalAll_Hexahedron and
! LagrangeGradientEvalAll_Hexahedron_, gradients of all Lagrange
! polynomials

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: x(3, 2)

x(:, 1) = [0.2_DFP, -0.3_DFP, 0.5_DFP]
x(:, 2) = [-0.6_DFP, 0.4_DFP, 0.1_DFP]

! Test 1: order 1, node 1 is (-1, -1, -1)
! Its polynomial is (1 - x) (1 - y) (1 - z) / 8
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: g(2, 8, 3)

  xij = EquidistancePoint_Hexahedron(order=1_I4B)
  g = LagrangeGradientEvalAll_Hexahedron(order=1_I4B, x=x, xij=xij)
  CALL OK(MAXVAL(ABS(g(:, 1, 1) + 0.125_DFP * (1.0_DFP - x(2, :)) &
                     * (1.0_DFP - x(3, :)))) .LT. tol, "node 1: d/dx")
  CALL OK(MAXVAL(ABS(g(:, 1, 2) + 0.125_DFP * (1.0_DFP - x(1, :)) &
                     * (1.0_DFP - x(3, :)))) .LT. tol, "node 1: d/dy")
  CALL OK(MAXVAL(ABS(g(:, 1, 3) + 0.125_DFP * (1.0_DFP - x(1, :)) &
                     * (1.0_DFP - x(2, :)))) .LT. tol, "node 1: d/dz")
END BLOCK

! Test 2: order 2, the polynomials sum to 1, so the gradients sum to 0
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: g(2, 27, 3)

  xij = EquidistancePoint_Hexahedron(order=2_I4B)
  g = LagrangeGradientEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij)
  CALL OK(MAXVAL(ABS(SUM(g, dim=2))) .LT. tol, "monomial: sum is zero")
  g = LagrangeGradientEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, &
                                         basisType=poly%legendre)
  CALL OK(MAXVAL(ABS(SUM(g, dim=2))) .LT. tol, "Legendre: sum is zero")
END BLOCK

! Test 3: the basis used for the coefficients does not change the result
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: g1(2, 27, 3), g2(2, 27, 3), g3(2, 27, 3)

  xij = EquidistancePoint_Hexahedron(order=2_I4B)
  g1 = LagrangeGradientEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij)
  g2 = LagrangeGradientEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, &
                                          basisType=poly%legendre)
  g3 = LagrangeGradientEvalAll_Hexahedron(order=2_I4B, x=x, xij=xij, &
                                          basisType=poly%hierarchical)
  CALL OK(MAXVAL(ABS(g1 - g2)) .LT. tol, "monomial equals Legendre")
  CALL OK(MAXVAL(ABS(g1 - g3)) .LT. tol, "monomial equals hierarchical")
END BLOCK

! Test 4: the subroutine writes into a larger array
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: g(2, 8, 3), ans(4, 10, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  xij = EquidistancePoint_Hexahedron(order=1_I4B)
  g = LagrangeGradientEvalAll_Hexahedron(order=1_I4B, x=x, xij=xij)
  CALL LagrangeGradientEvalAll_Hexahedron_(order=1_I4B, x=x, xij=xij, &
                                           ans=ans, dim1=dim1, dim2=dim2, &
                                           dim3=dim3)
  CALL OK(dim1 .EQ. 2 .AND. dim2 .EQ. 8 .AND. dim3 .EQ. 3, &
          "subroutine: dims are 2, 8, 3")
  CALL OK(MAXVAL(ABS(ans(1:2, 1:8, 1:3) - g)) .LT. tol, &
          "subroutine: same values as the function")
END BLOCK

END PROGRAM main

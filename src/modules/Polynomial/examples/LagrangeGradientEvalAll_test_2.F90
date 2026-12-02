!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Gradients of Lagrange polynomials on several elements

PROGRAM main
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: line, the derivative of x^3 is 3 x^2 with both bases
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(1, 2), ans(2, 4, 1)

  xij = EquidistancePoint(order=3_I4B, elemType=Line)
  x(1, :) = [-0.4_DFP, 0.7_DFP]

  ans = LagrangeGradientEvalAll(order=3_I4B, elemType=Line, x=x, xij=xij, &
                                domainName="BIUNIT")
  CALL OK(ALL(ABS(MATMUL(ans(:, :, 1), xij(1, :)**3) - &
                  3.0_DFP * x(1, :)**2) .LT. tol), "Line: Monomial")

  ans = LagrangeGradientEvalAll(order=3_I4B, elemType=Line, x=x, xij=xij, &
                                domainName="BIUNIT", &
                                basisType=polyopt%Legendre)
  CALL OK(ALL(ABS(MATMUL(ans(:, :, 1), xij(1, :)**3) - &
                  3.0_DFP * x(1, :)**2) .LT. tol), "Line: Legendre")
END BLOCK

! Test 2: linear triangle, the gradients are constant
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(2, 1), ans(1, 3, 2)

  xij = EquidistancePoint(order=1_I4B, elemType=Triangle)
  x(:, 1) = [0.2_DFP, 0.3_DFP]
  ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Triangle, x=x, &
                                xij=xij, domainName="UNIT")
  CALL OK(ALL(ABS(ans(1, :, 1) - [-1.0_DFP, 1.0_DFP, 0.0_DFP]) &
              .LT. tol), "Triangle: x derivatives")
  CALL OK(ALL(ABS(ans(1, :, 2) - [-1.0_DFP, 0.0_DFP, 1.0_DFP]) &
              .LT. tol), "Triangle: y derivatives")
END BLOCK

! Test 3: quadratic triangle, f = x^2 + x y, with reused coefficients
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), f(:)
  REAL(DFP) :: x(2, 2), ans(2, 6, 2), coeff(6, 6)
  LOGICAL(LGT) :: firstCall
  INTEGER(I4B) :: ii

  xij = EquidistancePoint(order=2_I4B, elemType=Triangle)
  f = xij(1, :)**2 + xij(1, :) * xij(2, :)
  x(:, 1) = [0.2_DFP, 0.3_DFP]
  x(:, 2) = [0.6_DFP, 0.1_DFP]
  coeff = 0.0_DFP

  DO ii = 1, 2
    firstCall = ii .EQ. 1
    ans = LagrangeGradientEvalAll( &
          order=2_I4B, elemType=Triangle, x=x, xij=xij, &
          domainName="UNIT", coeff=coeff, firstCall=firstCall)
    CALL OK(ALL(ABS(MATMUL(ans(:, :, 1), f) - &
                    2.0_DFP * x(1, :) - x(2, :)) .LT. tol), &
            "Triangle: x derivative of x^2 + x y")
    CALL OK(ALL(ABS(MATMUL(ans(:, :, 2), f) - x(1, :)) .LT. tol), &
            "Triangle: y derivative of x^2 + x y")
  END DO
END BLOCK

! Test 4: quadrangle, f = x^2 y
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), f(:)
  REAL(DFP) :: x(2, 2), ans(2, 9, 2)

  xij = EquidistancePoint(order=2_I4B, elemType=Quadrangle)
  f = xij(1, :)**2 * xij(2, :)
  x(:, 1) = [0.2_DFP, -0.3_DFP]
  x(:, 2) = [-0.6_DFP, 0.5_DFP]
  ans = LagrangeGradientEvalAll(order=2_I4B, elemType=Quadrangle, x=x, &
                                xij=xij, domainName="BIUNIT")
  CALL OK(ALL(ABS(MATMUL(ans(:, :, 1), f) - &
                  2.0_DFP * x(1, :) * x(2, :)) .LT. tol), &
          "Quadrangle: x derivative of x^2 y")
  CALL OK(ALL(ABS(MATMUL(ans(:, :, 2), f) - x(1, :)**2) .LT. tol), &
          "Quadrangle: y derivative of x^2 y")
END BLOCK

! Test 5: hexahedron, f = x y z
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), f(:)
  REAL(DFP) :: x(3, 1), ans(1, 8, 3)
  INTEGER(I4B) :: ii
  REAL(DFP) :: grad(3)

  xij = EquidistancePoint(order=1_I4B, elemType=Hexahedron)
  f = xij(1, :) * xij(2, :) * xij(3, :)
  x(:, 1) = [0.2_DFP, -0.3_DFP, 0.7_DFP]
  grad = [x(2, 1) * x(3, 1), x(1, 1) * x(3, 1), x(1, 1) * x(2, 1)]
  ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Hexahedron, x=x, &
                                xij=xij, domainName="BIUNIT")
  DO ii = 1, 3
    CALL OK(ABS(DOT_PRODUCT(ans(1, :, ii), f) - grad(ii)) .LT. tol, &
            "Hexahedron: derivative of x y z")
  END DO
END BLOCK

! Test 6: linear tetrahedron, f = x + 2 y + 3 z
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), f(:)
  REAL(DFP) :: x(3, 1), ans(1, 4, 3)
  INTEGER(I4B) :: ii

  xij = EquidistancePoint(order=1_I4B, elemType=Tetrahedron)
  f = xij(1, :) + 2.0_DFP * xij(2, :) + 3.0_DFP * xij(3, :)
  x(:, 1) = [0.1_DFP, 0.2_DFP, 0.4_DFP]
  ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Tetrahedron, x=x, &
                                xij=xij, domainName="UNIT")
  DO ii = 1, 3
    CALL OK(ABS(DOT_PRODUCT(ans(1, :, ii), f) - REAL(ii, DFP)) .LT. tol, &
            "Tetrahedron: derivative of x + 2 y + 3 z")
  END DO
END BLOCK

! Test 7: quadratic tetrahedron, f = x y + z^2
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :), f(:)
  REAL(DFP) :: x(3, 1), ans(1, 10, 3)

  xij = EquidistancePoint(order=2_I4B, elemType=Tetrahedron)
  f = xij(1, :) * xij(2, :) + xij(3, :)**2
  x(:, 1) = [0.1_DFP, 0.2_DFP, 0.4_DFP]
  ans = LagrangeGradientEvalAll(order=2_I4B, elemType=Tetrahedron, x=x, &
                                xij=xij, domainName="UNIT")
  CALL OK(ABS(DOT_PRODUCT(ans(1, :, 1), f) - x(2, 1)) .LT. tol, &
          "Tetrahedron: x derivative of x y + z^2")
  CALL OK(ABS(DOT_PRODUCT(ans(1, :, 2), f) - x(1, 1)) .LT. tol, &
          "Tetrahedron: y derivative of x y + z^2")
  CALL OK(ABS(DOT_PRODUCT(ans(1, :, 3), f) - 2.0_DFP * x(3, 1)) &
          .LT. tol, "Tetrahedron: z derivative of x y + z^2")
END BLOCK
END PROGRAM main

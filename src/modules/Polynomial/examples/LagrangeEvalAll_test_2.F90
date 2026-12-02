!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Lagrange polynomials on several elements, reuse of coefficients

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
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: polynomial j is 1 at node j and 0 at the other nodes
CALL TestNodes(elemType=Line, order=4_I4B, domainName="BIUNIT", &
               label="Line")
CALL TestNodes(elemType=Triangle, order=3_I4B, domainName="UNIT", &
               label="Triangle")
CALL TestNodes(elemType=Quadrangle, order=2_I4B, domainName="BIUNIT", &
               label="Quadrangle")
CALL TestNodes(elemType=Tetrahedron, order=2_I4B, domainName="UNIT", &
               label="Tetrahedron")
CALL TestNodes(elemType=Hexahedron, order=2_I4B, domainName="BIUNIT", &
               label="Hexahedron")

! Test 2: linear triangle, the values are 1 - x - y, x and y
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(2, 1), ans(1, 3)
  xij = EquidistancePoint(order=1_I4B, elemType=Triangle)
  x(:, 1) = [0.2_DFP, 0.3_DFP]
  ans = LagrangeEvalAll(order=1_I4B, elemType=Triangle, x=x, xij=xij, &
                        domainName="UNIT")
  CALL OK(ALL(ABS(ans(1, :) - [0.5_DFP, 0.2_DFP, 0.3_DFP]) .LT. tol), &
          "Triangle: barycentric coordinates")
END BLOCK

! Test 3: the second call reuses the coefficients of the first call
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(2, 2), coeff(6, 6), coeff0(6, 6), y1(2, 6), y2(2, 6)
  LOGICAL(LGT) :: firstCall

  xij = EquidistancePoint(order=2_I4B, elemType=Triangle)
  x(:, 1) = [0.2_DFP, 0.3_DFP]
  x(:, 2) = [0.6_DFP, 0.1_DFP]

  firstCall = .TRUE.
  coeff = 0.0_DFP
  y1 = LagrangeEvalAll(order=2_I4B, elemType=Triangle, x=x, xij=xij, &
                       domainName="UNIT", coeff=coeff, firstCall=firstCall)
  coeff0 = coeff

  firstCall = .FALSE.
  y2 = LagrangeEvalAll(order=2_I4B, elemType=Triangle, x=x, xij=xij, &
                       domainName="UNIT", coeff=coeff, firstCall=firstCall)
  CALL OK(ALL(coeff .EQ. coeff0), "Reuse: coefficients do not change")
  CALL OK(ALL(ABS(y1 - y2) .LT. tol), "Reuse: same values")
END BLOCK

! Test 4: the basis does not change the polynomials
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: x(1, 3), y1(3, 4), y2(3, 4)

  xij = EquidistancePoint(order=3_I4B, elemType=Line)
  x(1, :) = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  y1 = LagrangeEvalAll(order=3_I4B, elemType=Line, x=x, xij=xij, &
                       domainName="BIUNIT", basisType=polyopt%Monomial)
  y2 = LagrangeEvalAll(order=3_I4B, elemType=Line, x=x, xij=xij, &
                       domainName="BIUNIT", basisType=polyopt%Legendre)
  CALL OK(ALL(ABS(y1 - y2) .LT. tol), "Line: Monomial and Legendre agree")
END BLOCK

CONTAINS

SUBROUTINE TestNodes(elemType, order, domainName, label)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! element type
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the polynomials
  CHARACTER(*), INTENT(IN) :: domainName
  !! reference domain
  CHARACTER(*), INTENT(IN) :: label
  !! name of the element

  REAL(DFP), ALLOCATABLE :: xij(:, :), x(:, :), xij0(:, :), ans(:, :)
  INTEGER(I4B) :: i

  xij = EquidistancePoint(order=order, elemType=elemType)
  x = xij
  xij0 = xij
  ans = LagrangeEvalAll(order=order, elemType=elemType, x=x, xij=xij, &
                        domainName=domainName)
  CALL OK(ALL(SHAPE(ans) .EQ. [SIZE(x, 2), SIZE(xij, 2)]), &
          label//": shape")
  CALL OK(ALL(xij .EQ. xij0), label//": nodes do not change")

  DO i = 1, SIZE(ans, 1)
    ans(i, i) = ans(i, i) - 1.0_DFP
  END DO
  CALL OK(ALL(ABS(ans) .LT. tol), label//": identity at the nodes")

  ! partition of unity inside the element
  x = 0.0_DFP
  x(:, 1) = 0.15_DFP
  x(:, 2) = 0.2_DFP
  ans = LagrangeEvalAll(order=order, elemType=elemType, x=x(:, 1:2), &
                        xij=xij, domainName=domainName)
  CALL OK(ALL(ABS(SUM(ans, DIM=2) - 1.0_DFP) .LT. tol), &
          label//": partition of unity")
END SUBROUTINE TestNodes
END PROGRAM main

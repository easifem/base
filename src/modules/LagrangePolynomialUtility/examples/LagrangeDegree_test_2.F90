!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Monomial exponents on two and three dimensional elements

PROGRAM main
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: triangle of order 2
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=2_I4B, elemType=Triangle)
  CALL OK(ALL(SHAPE(degree) .EQ. [6, 2]), "Triangle: shape")
  CALL OK(ALL(degree(:, 1) .EQ. [0, 1, 2, 0, 1, 0]), &
          "Triangle: powers of x")
  CALL OK(ALL(degree(:, 2) .EQ. [0, 0, 0, 1, 1, 2]), &
          "Triangle: powers of y")
END BLOCK

! Test 2: quadrangle of order 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=1_I4B, elemType=Quadrangle)
  CALL OK(ALL(SHAPE(degree) .EQ. [4, 2]), "Quadrangle: shape")
  CALL OK(ALL(degree(:, 1) .EQ. [0, 1, 0, 1]), "Quadrangle: powers of x")
  CALL OK(ALL(degree(:, 2) .EQ. [0, 0, 1, 1]), "Quadrangle: powers of y")
END BLOCK

! Test 3: tetrahedron of order 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=1_I4B, elemType=Tetrahedron)
  CALL OK(ALL(SHAPE(degree) .EQ. [4, 3]), "Tetrahedron: shape")
  CALL OK(ALL(degree(:, 1) .EQ. [0, 1, 0, 0]), "Tetrahedron: powers of x")
  CALL OK(ALL(degree(:, 2) .EQ. [0, 0, 1, 0]), "Tetrahedron: powers of y")
  CALL OK(ALL(degree(:, 3) .EQ. [0, 0, 0, 1]), "Tetrahedron: powers of z")
END BLOCK

! Test 4: hexahedron of order 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=1_I4B, elemType=Hexahedron)
  CALL OK(ALL(SHAPE(degree) .EQ. [8, 3]), "Hexahedron: shape")
  CALL OK(ALL(degree(1, :) .EQ. 0), "Hexahedron: first monomial is 1")
  CALL OK(ALL(degree(8, :) .EQ. 1), "Hexahedron: last monomial is xyz")
  CALL OK(ALL(SUM(degree, DIM=1) .EQ. 4), &
          "Hexahedron: each coordinate is in four monomials")
END BLOCK

! Test 5: the number of rows is the number of degrees of freedom
BLOCK
  INTEGER(I4B) :: elems(4), ii, order
  elems = [Triangle, Quadrangle, Tetrahedron, Hexahedron]
  DO ii = 1, SIZE(elems)
    DO order = 0, 4
      CALL OK(SIZE(LagrangeDegree(order=order, elemType=elems(ii)), 1) &
              .EQ. LagrangeDOF(order=order, elemType=elems(ii)), &
              "Rows equal the number of degrees of freedom")
    END DO
  END DO
END BLOCK
END PROGRAM main

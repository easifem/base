!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Vandermonde matrix from an order and from a degree table

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: triangle of order 1, the columns are 1, x and y
BLOCK
  REAL(DFP) :: xij(2, 2), ans(4, 5)
  INTEGER(I4B) :: nrow, ncol

  xij(:, 1) = [0.5_DFP, 2.0_DFP]
  xij(:, 2) = [-1.0_DFP, 3.0_DFP]
  ans = -99.0_DFP
  CALL LagrangeVandermonde_(xij=xij, order=1_I4B, elemType=Triangle, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "Triangle: nrow and ncol")
  CALL OK(ALL(ABS(ans(1:2, 1) - 1.0_DFP) .LT. tol), &
          "Triangle: first column is 1")
  CALL OK(ALL(ABS(ans(1:2, 2) - xij(1, :)) .LT. tol), &
          "Triangle: second column is x")
  CALL OK(ALL(ABS(ans(1:2, 3) - xij(2, :)) .LT. tol), &
          "Triangle: third column is y")
  CALL OK(ALL(ans(3:4, :) .EQ. -99.0_DFP) .AND. &
          ALL(ans(1:2, 4:5) .EQ. -99.0_DFP), &
          "Triangle: the other entries do not change")
END BLOCK

! Test 2: tetrahedron of order 1, the columns are 1, x, y and z
BLOCK
  REAL(DFP) :: xij(3, 2), ans(2, 4)
  INTEGER(I4B) :: nrow, ncol

  xij(:, 1) = [0.5_DFP, 2.0_DFP, 3.0_DFP]
  xij(:, 2) = [-1.0_DFP, 4.0_DFP, 0.25_DFP]
  CALL LagrangeVandermonde_(xij=xij, order=1_I4B, elemType=Tetrahedron, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 4, "Tetrahedron: nrow and ncol")
  CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), &
          "Tetrahedron: first column is 1")
  CALL OK(ALL(ABS(ans(:, 2:4) - TRANSPOSE(xij)) .LT. tol), &
          "Tetrahedron: other columns are x, y, z")
END BLOCK

! Test 3: a degree table with the monomials 1, x y and x^2 y^3
BLOCK
  REAL(DFP) :: xij(2, 2), ans(2, 3)
  INTEGER(I4B) :: degree(3, 2), nrow, ncol

  xij(:, 1) = [0.5_DFP, 2.0_DFP]
  xij(:, 2) = [-1.0_DFP, 3.0_DFP]
  degree(:, 1) = [0, 1, 2]
  degree(:, 2) = [0, 1, 3]
  CALL LagrangeVandermonde_(xij=xij, degree=degree, ans=ans, nrow=nrow, &
                            ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "Degree table: nrow and ncol")
  CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), "Degree table: 1")
  CALL OK(ALL(ABS(ans(:, 2) - [1.0_DFP, -3.0_DFP]) .LT. tol), &
          "Degree table: x y")
  CALL OK(ALL(ABS(ans(:, 3) - [2.0_DFP, 27.0_DFP]) .LT. tol), &
          "Degree table: x^2 y^3")
END BLOCK

! Test 4: a degree table in one and in three dimensions
BLOCK
  REAL(DFP) :: x1(1, 2), x3(3, 1), ans1(2, 1), ans3(1, 1)
  INTEGER(I4B) :: degree1(1, 1), degree3(1, 3), nrow, ncol

  x1(1, :) = [2.0_DFP, -3.0_DFP]
  degree1 = 3
  CALL LagrangeVandermonde_(xij=x1, degree=degree1, ans=ans1, nrow=nrow, &
                            ncol=ncol)
  CALL OK(ALL(ABS(ans1(:, 1) - [8.0_DFP, -27.0_DFP]) .LT. tol), &
          "Degree table: x^3")

  x3(:, 1) = [2.0_DFP, 3.0_DFP, 0.5_DFP]
  degree3(1, :) = [1, 2, 1]
  CALL LagrangeVandermonde_(xij=x3, degree=degree3, ans=ans3, nrow=nrow, &
                            ncol=ncol)
  CALL OK(ABS(ans3(1, 1) - 9.0_DFP) .LT. tol, "Degree table: x y^2 z")
END BLOCK

! Test 5: the function gives the same matrix as the subroutine
BLOCK
  REAL(DFP) :: xij(2, 3), ans(3, 6)
  REAL(DFP), ALLOCATABLE :: v(:, :)
  INTEGER(I4B) :: nrow, ncol

  xij(1, :) = [0.1_DFP, 0.7_DFP, 0.3_DFP]
  xij(2, :) = [0.2_DFP, 0.1_DFP, 0.6_DFP]
  CALL LagrangeVandermonde_(xij=xij, order=2_I4B, elemType=Triangle, &
                            ans=ans, nrow=nrow, ncol=ncol)
  v = LagrangeVandermonde(xij=xij, order=2_I4B, elemType=Triangle)
  CALL OK(ALL(SHAPE(v) .EQ. [3, 6]), "Function: shape")
  CALL OK(ALL(ABS(v - ans) .LT. tol), "Function: same values")
END BLOCK
END PROGRAM main

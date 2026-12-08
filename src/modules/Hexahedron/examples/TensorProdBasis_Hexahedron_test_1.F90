!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing TensorProdBasis_Hexahedron, OrthogonalBasis_Hexahedron
! and OrthogonalBasis_Hexahedron_, tensor product bases

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: OrthogonalBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: OrthogonalBasis_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(3, 3)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: monomials, p=q=r=1
! Mode (i, j, k) is column i + 2 (j - 1) + 4 (k - 1)
BLOCK
  REAL(DFP) :: b(3, 8)

  b = TensorProdBasis_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                 basisType1=poly%monomial, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(b(:, 1) - 1.0_DFP)) .LT. tol, "column 1 is 1")
  CALL OK(MAXVAL(ABS(b(:, 2) - xij(1, :))) .LT. tol, "column 2 is x")
  CALL OK(MAXVAL(ABS(b(:, 3) - xij(2, :))) .LT. tol, "column 3 is y")
  CALL OK(MAXVAL(ABS(b(:, 5) - xij(3, :))) .LT. tol, "column 5 is z")
  CALL OK(MAXVAL(ABS(b(:, 8) - xij(1, :) * xij(2, :) * xij(3, :))) &
          .LT. tol, "column 8 is xyz")
END BLOCK

! Test 2: Legendre in x, monomial in y and z, p=2, q=r=1
! Column 3 is P2(x) = (3 x^2 - 1) / 2, column 12 is P2(x) y z
BLOCK
  REAL(DFP) :: b(3, 12), p2(3)

  b = OrthogonalBasis_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  p2 = 0.5_DFP * (3.0_DFP * xij(1, :)**2 - 1.0_DFP)
  CALL OK(MAXVAL(ABS(b(:, 3) - p2)) .LT. tol, "column 3 is P2(x)")
  CALL OK(MAXVAL(ABS(b(:, 12) - p2 * xij(2, :) * xij(3, :))) .LT. tol, &
          "column 12 is P2(x) y z")
END BLOCK

! Test 3: the subroutine writes into a larger array
BLOCK
  REAL(DFP) :: b(3, 12), ans(5, 20)
  INTEGER(I4B) :: nrow, ncol

  b = TensorProdBasis_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                 basisType1=poly%legendre, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  CALL OrthogonalBasis_Hexahedron_(p=2_I4B, q=1_I4B, r=1_I4B, xij=xij, &
                                   basisType1=poly%legendre, &
                                   basisType2=poly%monomial, &
                                   basisType3=poly%monomial, ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 12, "subroutine: nrow=3, ncol=12")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:12) - b)) .LT. tol, &
          "subroutine: same values as the function")
END BLOCK

! Test 4: points given as a grid x, y, z with 2 values each
! The grid has 2 * 2 * 2 = 8 points, x varies fastest
BLOCK
  REAL(DFP), ALLOCATABLE :: b(:, :)
  REAL(DFP) :: x(2), y(2), z(2)

  x = [-0.5_DFP, 0.5_DFP]
  y = [-0.25_DFP, 0.75_DFP]
  z = [0.1_DFP, 0.3_DFP]
  b = TensorProdBasis_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, x=x, y=y, &
                                 z=z, basisType1=poly%monomial, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  CALL OK(ALL(SHAPE(b) .EQ. [8, 8]), "grid: shape is (8, 8)")
  CALL OK(ABS(b(8, 8) - x(2) * y(2) * z(2)) .LT. tol, &
          "grid: point 8, column 8 is x(2) y(2) z(2)")
END BLOCK

END PROGRAM main

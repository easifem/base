!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing TensorProdBasisGradient_Hexahedron and
! OrthogonalBasisGradient_Hexahedron_, gradients of tensor product bases

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: &
  OrthogonalBasisGradient_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  OrthogonalBasisGradient_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: &
  TensorProdBasisGradient_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(3, 3)

xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP, 0.1_DFP]

! Test 1: monomials p=q=r=1, mode 8 is xyz
! Its gradient is (yz, xz, xy)
BLOCK
  REAL(DFP) :: g(3, 8, 3)

  g = TensorProdBasisGradient_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, &
                                         xij=xij, &
                                         basisType1=poly%monomial, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(g(:, 8, 1) - xij(2, :) * xij(3, :))) .LT. tol, &
          "d/dx of xyz is yz")
  CALL OK(MAXVAL(ABS(g(:, 8, 2) - xij(1, :) * xij(3, :))) .LT. tol, &
          "d/dy of xyz is xz")
  CALL OK(MAXVAL(ABS(g(:, 8, 3) - xij(1, :) * xij(2, :))) .LT. tol, &
          "d/dz of xyz is xy")
END BLOCK

! Test 2: monomials p=q=r=1, mode 3 is y, mode 1 is 1
BLOCK
  REAL(DFP) :: g(3, 8, 3)

  g = OrthogonalBasisGradient_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, &
                                         xij=xij, &
                                         basisType1=poly%monomial, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(g(:, 1, :))) .LT. tol, "constant mode: zero gradient")
  CALL OK(MAXVAL(ABS(g(:, 3, 1))) .LT. tol .AND. &
          MAXVAL(ABS(g(:, 3, 2) - 1.0_DFP)) .LT. tol .AND. &
          MAXVAL(ABS(g(:, 3, 3))) .LT. tol, "gradient of y is (0, 1, 0)")
END BLOCK

! Test 3: Legendre p=2, monomial q=r=1, mode 12 is P2(x) y z
! Its gradient is (3 x y z, P2(x) z, P2(x) y)
BLOCK
  REAL(DFP) :: g(3, 12, 3), p2(3)

  g = TensorProdBasisGradient_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, &
                                         xij=xij, &
                                         basisType1=poly%legendre, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  p2 = 0.5_DFP * (3.0_DFP * xij(1, :)**2 - 1.0_DFP)
  CALL OK(MAXVAL(ABS(g(:, 12, 1) - 3.0_DFP * xij(1, :) * xij(2, :) &
                     * xij(3, :))) .LT. tol, "d/dx of P2(x) y z")
  CALL OK(MAXVAL(ABS(g(:, 12, 2) - p2 * xij(3, :))) .LT. tol, &
          "d/dy of P2(x) y z")
  CALL OK(MAXVAL(ABS(g(:, 12, 3) - p2 * xij(2, :))) .LT. tol, &
          "d/dz of P2(x) y z")
END BLOCK

! Test 4: the subroutine writes into a larger array
BLOCK
  REAL(DFP) :: g(3, 8, 3), ans(4, 10, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  g = TensorProdBasisGradient_Hexahedron(p=1_I4B, q=1_I4B, r=1_I4B, &
                                         xij=xij, &
                                         basisType1=poly%monomial, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  CALL OrthogonalBasisGradient_Hexahedron_(p=1_I4B, q=1_I4B, r=1_I4B, &
                                           xij=xij, &
                                           basisType1=poly%monomial, &
                                           basisType2=poly%monomial, &
                                           basisType3=poly%monomial, &
                                           ans=ans, dim1=dim1, &
                                           dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. 3 .AND. dim2 .EQ. 8 .AND. dim3 .EQ. 3, &
          "subroutine: dims are 3, 8, 3")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:8, 1:3) - g)) .LT. tol, &
          "subroutine: same values as the function")
END BLOCK

END PROGRAM main

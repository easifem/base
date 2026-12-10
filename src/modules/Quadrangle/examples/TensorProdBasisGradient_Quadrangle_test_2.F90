!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing that TensorProdBasisGradient_Quadrangle uses basisType2
! in the x2 direction

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: TensorProdBasisGradient_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(2, 3), g(3, 9, 2), dx(3), dy(3)

xij(:, 1) = [0.2_DFP, -0.4_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP]
xij(:, 3) = [0.7_DFP, 0.9_DFP]

! Legendre in x and monomials in y, p=2, q=2
g = TensorProdBasisGradient_Quadrangle(p=2_I4B, q=2_I4B, xij=xij, &
                                       basisType1=poly%legendre, &
                                       basisType2=poly%monomial)

! Test 1: mode (1, 2) is x * y^2
BLOCK
  dx = xij(2, :)**2
  dy = 2.0_DFP * xij(1, :) * xij(2, :)
  CALL OK(MAXVAL(ABS(g(:, 8, 1) - dx)) .LT. tol, "d/dx of x * y^2")
  CALL OK(MAXVAL(ABS(g(:, 8, 2) - dy)) .LT. tol, "d/dy of x * y^2")
END BLOCK

! Test 2: mode (2, 2) is P2(x) * y^2 with P2(x) = (3 x^2 - 1) / 2
BLOCK
  dx = 3.0_DFP * xij(1, :) * xij(2, :)**2
  dy = (3.0_DFP * xij(1, :)**2 - 1.0_DFP) * xij(2, :)
  CALL OK(MAXVAL(ABS(g(:, 9, 1) - dx)) .LT. tol, "d/dx of P2(x) * y^2")
  CALL OK(MAXVAL(ABS(g(:, 9, 2) - dy)) .LT. tol, "d/dy of P2(x) * y^2")
END BLOCK

! Test 3: monomials in x and Jacobi(1, 2) in y, p=0, q=2
! P1(y) = (5 y - 1) / 2, so its y derivative is 5/2
BLOCK
  REAL(DFP) :: gj(3, 3, 2)

  gj = TensorProdBasisGradient_Quadrangle(p=0_I4B, q=2_I4B, xij=xij, &
                                          basisType1=poly%monomial, &
                                          basisType2=poly%jacobi, &
                                          alpha2=1.0_DFP, beta2=2.0_DFP)
  CALL OK(MAXVAL(ABS(gj(:, 2, 1))) .LT. tol, "d/dx of Jacobi P1(y) is 0")
  CALL OK(MAXVAL(ABS(gj(:, 2, 2) - 2.5_DFP)) .LT. tol, &
          "d/dy of Jacobi P1(y) is 5/2")
END BLOCK

END PROGRAM main

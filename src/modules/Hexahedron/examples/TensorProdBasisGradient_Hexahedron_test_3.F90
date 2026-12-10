!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing TensorProdBasis_Hexahedron and
! TensorProdBasisGradient_Hexahedron with order 0 in some directions

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: &
  TensorProdBasisGradient_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: npts = 200
REAL(DFP) :: xij(3, npts)
INTEGER(I4B) :: ii

DO ii = 1, npts
  xij(1, ii) = -1.0_DFP + 2.0_DFP * REAL(ii, DFP) / REAL(npts, DFP)
  xij(2, ii) = 0.5_DFP * xij(1, ii)
  xij(3, ii) = -0.25_DFP * xij(1, ii)
END DO

! Test 1: order 0 has one basis function, with a zero gradient
BLOCK
  REAL(DFP) :: b(npts, 1), g(npts, 1, 3)

  b = TensorProdBasis_Hexahedron(p=0_I4B, q=0_I4B, r=0_I4B, xij=xij, &
                                 basisType1=poly%monomial, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  g = TensorProdBasisGradient_Hexahedron(p=0_I4B, q=0_I4B, r=0_I4B, &
                                         xij=xij, &
                                         basisType1=poly%monomial, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(b - 1.0_DFP)) .LT. tol, "p=q=r=0: the constant 1")
  CALL OK(MAXVAL(ABS(g)) .LT. tol, "p=q=r=0: zero gradient")
END BLOCK

! Test 2: p=1, q=r=0 has the functions 1 and x
BLOCK
  REAL(DFP) :: b(npts, 2), g(npts, 2, 3)

  b = TensorProdBasis_Hexahedron(p=1_I4B, q=0_I4B, r=0_I4B, xij=xij, &
                                 basisType1=poly%monomial, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  g = TensorProdBasisGradient_Hexahedron(p=1_I4B, q=0_I4B, r=0_I4B, &
                                         xij=xij, &
                                         basisType1=poly%monomial, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(b(:, 1) - 1.0_DFP)) .LT. tol .AND. &
          MAXVAL(ABS(b(:, 2) - xij(1, :))) .LT. tol, &
          "p=1,q=r=0: the functions 1 and x")
  CALL OK(MAXVAL(ABS(g(:, 1, :))) .LT. tol .AND. &
          MAXVAL(ABS(g(:, 2, 1) - 1.0_DFP)) .LT. tol .AND. &
          MAXVAL(ABS(g(:, 2, 2:3))) .LT. tol, &
          "p=1,q=r=0: the gradients of 1 and x")
END BLOCK

! Test 3: p=q=1, r=0, function 4 is xy with the gradient (y, x, 0)
BLOCK
  REAL(DFP) :: b(npts, 4), g(npts, 4, 3)

  b = TensorProdBasis_Hexahedron(p=1_I4B, q=1_I4B, r=0_I4B, xij=xij, &
                                 basisType1=poly%monomial, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  g = TensorProdBasisGradient_Hexahedron(p=1_I4B, q=1_I4B, r=0_I4B, &
                                         xij=xij, &
                                         basisType1=poly%monomial, &
                                         basisType2=poly%monomial, &
                                         basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(b(:, 4) - xij(1, :) * xij(2, :))) .LT. tol, &
          "p=q=1,r=0: function 4 is xy")
  CALL OK(MAXVAL(ABS(g(:, 4, 1) - xij(2, :))) .LT. tol .AND. &
          MAXVAL(ABS(g(:, 4, 2) - xij(1, :))) .LT. tol .AND. &
          MAXVAL(ABS(g(:, 4, 3))) .LT. tol, &
          "p=q=1,r=0: the gradient of xy is (y, x, 0)")
END BLOCK

END PROGRAM main

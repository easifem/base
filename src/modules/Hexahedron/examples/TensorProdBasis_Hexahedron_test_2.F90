!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing TensorProdBasis_Hexahedron with order 0 in all
! directions

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: TensorProdBasis_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: order 0 has one basis function, the constant 1
BLOCK
  REAL(DFP) :: xij(3, 2), b(2, 1)

  xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
  xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
  b = TensorProdBasis_Hexahedron(p=0_I4B, q=0_I4B, r=0_I4B, xij=xij, &
                                 basisType1=poly%monomial, &
                                 basisType2=poly%monomial, &
                                 basisType3=poly%monomial)
  CALL OK(MAXVAL(ABS(b - 1.0_DFP)) .LT. tol, "order 0: the constant 1")
END BLOCK

END PROGRAM main

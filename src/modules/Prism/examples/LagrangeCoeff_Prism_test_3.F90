!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing LagrangeCoeff_Prism with interpolation points
!
! With the monomial basis, column i of the coefficient matrix equals the
! coefficients from the overload with xij and i.
! With any basis, the coefficient matrix is the inverse of the
! Vandermonde matrix, so the Lagrange polynomials are 1 at their node.

PROGRAM main
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism
USE PrismInterpolationUtility, ONLY: LagrangeCoeff_Prism
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), ALLOCATABLE :: xij(:, :)

xij = EquidistancePoint_Prism(order=2_I4B)

! Test 1: monomial basis, column i is LagrangeCoeff_Prism(order, i, xij)
BLOCK
  REAL(DFP) :: coeff(18, 18), ci(18)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  coeff = LagrangeCoeff_Prism(order=2_I4B, xij=xij)
  isok = .TRUE.
  DO ii = 1, 18
    ci = LagrangeCoeff_Prism(order=2_I4B, i=ii, xij=xij)
    isok = isok .AND. ALL(ABS(coeff(:, ii) - ci) .LT. tol)
  END DO
  CALL OK(isok, "monomial: columns match the single coefficients")
END BLOCK

! Test 2: orthogonal basis on the unit prism
BLOCK
  REAL(DFP) :: coeff(18, 18), ans(18, 18), eye(18, 18)
  INTEGER(I4B) :: ii
  coeff = LagrangeCoeff_Prism(order=2_I4B, xij=xij, &
                              basisType=polyopt%Orthogonal, refPrism="UNIT")
  ans = LagrangeEvalAll_Prism(order=2_I4B, x=xij, xij=xij, coeff=coeff, &
                              firstCall=.FALSE., &
                              basisType=polyopt%Orthogonal, refPrism="UNIT")
  eye = 0.0_DFP
  DO ii = 1, 18
    eye(ii, ii) = 1.0_DFP
  END DO
  CALL OK(ALL(ABS(ans - eye) .LT. tol), &
          "orthogonal: stored coefficients give the delta at nodes")
END BLOCK

END PROGRAM main

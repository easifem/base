!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing LagrangeCoeff_Quadrangle with monomials in the x
! direction and Legendre polynomials in the y direction

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: LagrangeCoeff_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: p=1, q=2. The coefficients are the inverse of the basis matrix
BLOCK
  REAL(DFP) :: pts(2, 6), v(6, 6), c(6, 6), eye(6, 6), p2(6)
  INTEGER(I4B) :: ii

  pts(1, :) = [-1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP]
  pts(2, :) = [-1.0_DFP, -1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]

  ! v(ii, k2*2+k1+1) = x^k1 * P_k2(y), the x exponent varies fastest
  p2 = 0.5_DFP * (3.0_DFP * pts(2, :)**2 - 1.0_DFP)
  v(:, 1) = 1.0_DFP
  v(:, 2) = pts(1, :)
  v(:, 3) = pts(2, :)
  v(:, 4) = pts(1, :) * pts(2, :)
  v(:, 5) = p2
  v(:, 6) = pts(1, :) * p2

  c = LagrangeCoeff_Quadrangle(p=1_I4B, q=2_I4B, xij=pts, &
                               basisType1=poly%monomial, &
                               basisType2=poly%legendre)
  eye = 0.0_DFP
  DO ii = 1, 6
    eye(ii, ii) = 1.0_DFP
  END DO
  CALL OK(MAXVAL(ABS(MATMUL(v, c) - eye)) .LT. tol, &
          "monomial in x, Legendre in y: V C = I")
END BLOCK

END PROGRAM main

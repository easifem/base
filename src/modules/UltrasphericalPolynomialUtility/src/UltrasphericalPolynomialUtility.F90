! This program is a part of EASIFEM library
! Copyright (C) 2020-2021 Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Ultraspherical (Gegenbauer) polynomial utilities.
!
! This module works with the ultraspherical polynomials `C_n^lambda`.
! It gives their recurrence coefficients, norms, leading coefficients,
! quadrature rules, values, derivatives and transforms.
!
! The polynomials are orthogonal on `[-1, 1]` for the weight
! `(1-x^2)^(lambda-1/2)`.
!
! @note
! Use `lambda > 0`. The value `lambda = 0.5` gives the Legendre
! polynomials. The value `lambda = 0` is singular in several routines.
! @endnote
!
! Formula:
!   $$ C_0^\lambda = 1, \quad C_1^\lambda = 2\lambda x, \quad
!   w(x) = (1-x^2)^{\lambda-1/2} $$

MODULE UltrasphericalPolynomialUtility
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: UltrasphericalAlpha
PUBLIC :: UltrasphericalBeta
PUBLIC :: GetUltrasphericalRecurrenceCoeff
PUBLIC :: GetUltrasphericalRecurrenceCoeff2
PUBLIC :: UltrasphericalLeadingCoeff
PUBLIC :: UltrasphericalLeadingCoeffRatio
PUBLIC :: UltrasphericalNormSQR
PUBLIC :: UltrasphericalNormSQR2
PUBLIC :: UltrasphericalNormSQRRatio
PUBLIC :: UltrasphericalJacobiMatrix
PUBLIC :: UltrasphericalGaussQuadrature
PUBLIC :: UltrasphericalJacobiRadauMatrix
PUBLIC :: UltrasphericalGaussRadauQuadrature
PUBLIC :: UltrasphericalJacobiLobattoMatrix
PUBLIC :: UltrasphericalGaussLobattoQuadrature
PUBLIC :: UltrasphericalZeros
PUBLIC :: UltrasphericalQuadrature
PUBLIC :: UltrasphericalEval
PUBLIC :: UltrasphericalEvalAll
PUBLIC :: UltrasphericalEvalAll_
PUBLIC :: UltrasphericalGradientEvalAll
PUBLIC :: UltrasphericalGradientEvalAll_
PUBLIC :: UltrasphericalGradientEval
PUBLIC :: UltrasphericalLaplacianEvalAll
PUBLIC :: UltrasphericalLaplacianEvalAll_
PUBLIC :: UltrasphericalLaplacianEval
PUBLIC :: UltrasphericalEvalSum
PUBLIC :: UltrasphericalGradientEvalSum
PUBLIC :: UltrasphericalTransform
PUBLIC :: UltrasphericalTransform_
PUBLIC :: UltrasphericalInvTransform
PUBLIC :: UltrasphericalGradientCoeff
PUBLIC :: UltrasphericalDMatrix
PUBLIC :: UltrasphericalDMatEvenOdd

!----------------------------------------------------------------------------
!                                                        UltrasphericalAlpha
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return a monic recurrence diagonal coefficient.
!
! Returns the coefficient `alpha_n` of the monic recurrence of the
! ultraspherical polynomials.
! The result is always zero, because the weight is even.
!
! Returns:
!   ans : REAL(DFP) - coefficient `alpha_n`
!
! Formula:
!   $$ \pi_{n+1} = (x-\alpha_n)\,\pi_n - \beta_n\,\pi_{n-1} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalAlpha_test_1.F90)
!
! See also: [[UltrasphericalBeta]], [[GetUltrasphericalRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalAlpha(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient; the result does not depend on it
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5; the result does not depend on it
    REAL(DFP) :: ans
    !! value of `alpha_n`, always zero
  END FUNCTION UltrasphericalAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                        UltrasphericalBeta
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return a monic recurrence beta coefficient.
!
! Returns the coefficient `beta_n` of the monic recurrence of the
! ultraspherical polynomials.
! For `n = 0`, it returns the integral of the weight.
! For `n >= 1`, it returns the ratio of the monic squared norms of
! degree `n` and `n-1`.
! The function works for every `lambda > -0.5`, also for `lambda = 0`.
! For `lambda = 0`, `beta_0` is `pi`.
!
! Changes:
!   2026-12-08: `beta_0` uses a form that is regular at `lambda = 0` and
!   does not overflow for large `lambda`. Before, it was not finite there.
!
! Returns:
!   ans : REAL(DFP) - coefficient `beta_n`
!
! Formula:
!   $$ \beta_0 = \int_{-1}^{1} w(x)\,dx
!   = \frac{\sqrt{\pi}\,\Gamma(\lambda+1/2)}{\Gamma(\lambda+1)}, \quad
!   \beta_1 = \frac{1}{2(1+\lambda)} $$
!   $$ \beta_n = \frac{n(2\lambda+n-1)}{4(n+\lambda)(n+\lambda-1)},
!   \quad n \ge 2 $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalBeta_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalBeta_test_2.F90)
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalBeta_test_3.F90)
!   `beta_0` at `lambda = 0` and at large `lambda`
!
! See also: [[UltrasphericalAlpha]], [[GetUltrasphericalRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalBeta(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP) :: ans
    !! value of `beta_n`
  END FUNCTION UltrasphericalBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetUltrasphericalRecurrenceCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return monic three term recurrence coefficients.
!
! Returns the coefficients `alphaCoeff` and `betaCoeff` of the monic
! recurrence of the ultraspherical polynomials.
! Every entry of `alphaCoeff` is zero.
! The entry `betaCoeff(0)` holds the integral of the weight.
! The routine works for every `lambda > -0.5`, also for `lambda = 0`.
!
! The arrays start at index zero and hold `n` values.
! If `n <= 0`, the routine returns without writing anything.
!
! Changes:
!   2026-12-08: `betaCoeff(0)` uses a form that is regular at
!   `lambda = 0` and does not overflow for large `lambda`. Before, it was
!   not finite there.
!
! Formula:
!   $$ \pi_{j+1} = (x-\alpha_j)\,\pi_j - \beta_j\,\pi_{j-1} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/GetUltrasphericalRecurrenceCoeff_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/GetUltrasphericalRecurrenceCoeff_test_2.F90)
!   `lambda = 0`
!
! See also: [[UltrasphericalAlpha]], [[UltrasphericalBeta]]

INTERFACE
  MODULE PURE SUBROUTINE GetUltrasphericalRecurrenceCoeff(n, &
    & lambda, alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: alphaCoeff(0:n - 1)
    !! diagonal coefficients, all zero
    REAL(DFP), INTENT(OUT) :: betaCoeff(0:n - 1)
    !! beta coefficients, index zero holds the weight integral
  END SUBROUTINE GetUltrasphericalRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetUltrasphericalRecurrenceCoeff2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return standard three term recurrence coefficients.
!
! Returns the coefficients `A`, `B` and `C` of the standard recurrence
! of the ultraspherical polynomials `p_j`.
! The recurrence starts from `p_0 = 1` and `p_1 = 2 lambda x`.
! `B` is always zero, because the polynomials are even or odd.
!
! The arrays start at index zero and hold `n` values.
! If `n < 1`, the routine returns without writing anything.
!
! Formula:
!   $$ p_{j+1} = (A_j x + B_j)\,p_j - C_j\,p_{j-1} $$
!   $$ A_j = \frac{2(j+\lambda)}{j+1}, \quad B_j = 0, \quad
!   C_j = \frac{j+2\lambda-1}{j+1} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/GetUltrasphericalRecurrenceCoeff2_test_1.F90)
!
! See also: [[GetUltrasphericalRecurrenceCoeff]]

INTERFACE
  MODULE PURE SUBROUTINE GetUltrasphericalRecurrenceCoeff2(n, lambda, &
    & A, B, C)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5 and not zero
    REAL(DFP), INTENT(OUT) :: A(0:n - 1)
    !! multiplier of `x` in the recurrence
    REAL(DFP), INTENT(OUT) :: B(0:n - 1)
    !! constant term in the recurrence, always zero
    REAL(DFP), INTENT(OUT) :: C(0:n - 1)
    !! multiplier of the polynomial two degrees lower
  END SUBROUTINE GetUltrasphericalRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 UltrasphericalLeadingCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficient of the highest power.
!
! Returns the coefficient `k_n` of `x^n` in the ultraspherical
! polynomial of degree `n`.
!
! Returns:
!   ans : REAL(DFP) - leading coefficient `k_n`
!
! Formula:
!   $$ k_n = \frac{2^n\,\Gamma(n+\lambda)}{n!\,\Gamma(\lambda)} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLeadingCoeff_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLeadingCoeff_test_2.F90)
!
! See also: [[UltrasphericalLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalLeadingCoeff(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5 and not zero
    REAL(DFP) :: ans
    !! coefficient of `x^n`
  END FUNCTION UltrasphericalLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                           UltrasphericalLeadingCoeffRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of consecutive leading coefficients.
!
! Returns the ratio `k_{n+1} / k_n` of the leading coefficients of the
! ultraspherical polynomials of degree `n+1` and `n`.
!
! Returns:
!   ans : REAL(DFP) - ratio of the leading coefficients
!
! Formula:
!   $$ r_n = \frac{k_{n+1}}{k_n} = \frac{2(n+\lambda)}{n+1} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLeadingCoeffRatio_test_1.F90)
!
! See also: [[UltrasphericalLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalLeadingCoeffRatio(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree in the denominator, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP) :: ans
    !! ratio of the leading coefficients of degree `n+1` and `n`
  END FUNCTION UltrasphericalLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                     UltrasphericalNormSQR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the weighted squared norm.
!
! Returns the squared norm `h_n` of the ultraspherical polynomial of
! degree `n`.
! The norm uses the weight `(1-x^2)^(lambda-1/2)`.
!
! Returns:
!   ans : REAL(DFP) - squared norm `h_n`
!
! Formula:
!   $$ h_n = \int_{-1}^{1} C_n^{\lambda}(x)^2 w(x)\,dx
!   = \frac{2^{1-2\lambda}\pi\,\Gamma(n+2\lambda)}
!   {\Gamma(\lambda)^2 (n+\lambda)\, n!} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalNormSQR_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalNormSQR_test_2.F90)
!
! See also: [[UltrasphericalNormSQR2]], [[UltrasphericalNormSQRRatio]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalNormSQR(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5 and not zero
    REAL(DFP) :: ans
    !! squared norm `h_n`
  END FUNCTION UltrasphericalNormSQR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     UltrasphericalNormSQR2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return weighted squared norms from degree zero through n.
!
! Returns the squared norms `h_0, h_1, ..., h_n` of the ultraspherical
! polynomials.
! The norm uses the weight `(1-x^2)^(lambda-1/2)`.
!
! Returns:
!   ans : REAL(DFP)(0:n) - squared norms, `ans(j)` for degree `j`
!
! Formula:
!   $$ h_j = \int_{-1}^{1} C_j^{\lambda}(x)^2 w(x)\,dx,
!   \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalNormSQR2_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalNormSQR2_test_2.F90)
!
! See also: [[UltrasphericalNormSQR]], [[UltrasphericalNormSQRRatio]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalNormSQR2(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5 and not zero
    REAL(DFP) :: ans(0:n)
    !! squared norms of the degrees 0 to `n`
  END FUNCTION UltrasphericalNormSQR2
END INTERFACE

!----------------------------------------------------------------------------
!                                                UltrasphericalNormSQRRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of consecutive squared norms.
!
! Returns the ratio `h_{n+1} / h_n` of the squared norms of the
! ultraspherical polynomials of degree `n+1` and `n`.
! The norm uses the weight `(1-x^2)^(lambda-1/2)`.
!
! Returns:
!   ans : REAL(DFP) - ratio of the squared norms
!
! Formula:
!   $$ r_n = \frac{h_{n+1}}{h_n}
!   = \frac{(n+\lambda)(n+2\lambda)}{(n+1)(n+\lambda+1)} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalNormSQRRatio_test_1.F90)
!
! See also: [[UltrasphericalNormSQR]], [[UltrasphericalNormSQR2]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalNormSQRRatio(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree in the denominator, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5 and not zero
    REAL(DFP) :: ans
    !! ratio of the squared norms of degree `n+1` and `n`
  END FUNCTION UltrasphericalNormSQRRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                 UltrasphericalJacobiMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the Gauss Jacobi matrix of the ultraspherical family.
!
! Builds the symmetric tridiagonal Jacobi matrix with `n` rows.
! Its eigenvalues are the `n` Gauss nodes.
! The routine writes the diagonal to `D` and the off diagonal to `E`.
! The weight is even, so the diagonal is zero.
!
! If `alphaCoeff` and `betaCoeff` are present, the routine also returns
! the monic recurrence coefficients, indexed from zero.
! If `n < 1`, the routine returns without writing anything.
!
! Formula:
!   $$ J_{i,i} = \alpha_{i-1}, \quad J_{i,i+1} = \sqrt{\beta_i} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalJacobiMatrix_test_1.F90)
!
! See also: [[UltrasphericalGaussQuadrature]], [[UltrasphericalAlpha]],
! [[UltrasphericalBeta]]

INTERFACE
  MODULE PURE SUBROUTINE UltrasphericalJacobiMatrix(n, lambda, D, E, &
    &  alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size at least `n`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size at least `n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! monic recurrence coefficients `alpha`, indices `0` to `n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! monic recurrence coefficients `beta`, indices `0` to `n-1`
  END SUBROUTINE UltrasphericalJacobiMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                             UltrasphericalGaussQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the Gauss quadrature nodes and weights.
!
! Computes the `n` nodes and weights of the Gauss rule for the weight
! function `w(x)` of the ultraspherical family.
! The nodes are in increasing order.
! Each weight in `wt` belongs to the node with the same index in `pt`.
! The weights include `w(x)`, so their sum is the integral of `w(x)`
! over `[-1, 1]`.
!
! The rule integrates polynomials of degree up to `2n-1` exactly.
!
! Formula:
!   $$ \int_{-1}^{1} f(x)\,w(x)\,dx \approx \sum_i w_i f(x_i) $$
!   $$ w(x) = (1-x^2)^{\lambda-1/2} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGaussQuadrature_test_1.F90)
!
! See also: [[UltrasphericalJacobiMatrix]], [[UltrasphericalQuadrature]]

INTERFACE
  MODULE SUBROUTINE UltrasphericalGaussQuadrature(n, lambda, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature nodes, the size must be `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, the size must be `n`
  END SUBROUTINE UltrasphericalGaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                            UltrasphericalJacobiRadauMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the Gauss Radau Jacobi matrix of the ultraspherical family.
!
! Builds the symmetric tridiagonal Jacobi matrix with `n+1` rows.
! Its eigenvalues are the `n+1` Gauss Radau nodes.
! The routine writes the diagonal to `D` and the off diagonal to `E`.
! The routine changes the last diagonal and off diagonal entries.
! This makes the end point `a` a node.
!
! If `alphaCoeff` and `betaCoeff` are present, the routine also returns
! the monic recurrence coefficients of the Gauss rule with `n` nodes.
! If `n < 1`, the routine returns without writing anything.
!
! Formula:
!   $$ J_{i,i} = \alpha_{i-1}, \quad J_{i,i+1} = \sqrt{\beta_i} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalJacobiRadauMatrix_test_1.F90)
!
! See also: [[UltrasphericalGaussRadauQuadrature]],
! [[UltrasphericalJacobiMatrix]]

INTERFACE
  MODULE PURE SUBROUTINE UltrasphericalJacobiRadauMatrix(a, n, lambda, D, E, &
    & alphaCoeff, betaCoeff)
    REAL(DFP), INTENT(IN) :: a
    !! the fixed end point, either -1 or +1
    INTEGER(I4B), INTENT(IN) :: n
    !! the matrix has `n+1` rows, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size at least `n+1`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size at least `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! monic recurrence coefficients `alpha`, indices `0` to `n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! monic recurrence coefficients `beta`, indices `0` to `n-1`
  END SUBROUTINE UltrasphericalJacobiRadauMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                         UltrasphericalGaussRadauQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the Gauss Radau quadrature nodes and weights.
!
! Computes the `n+1` nodes and weights of the Gauss Radau rule.
! The end point `a` is one of the nodes.
! The nodes are in increasing order.
! Each weight in `wt` belongs to the node with the same index in `pt`.
! The weights include `w(x)`, so their sum is the integral of `w(x)`
! over `[-1, 1]`.
!
! The rule integrates polynomials of degree up to `2n` exactly.
!
! Formula:
!   $$ \int_{-1}^{1} f(x)\,w(x)\,dx \approx \sum_i w_i f(x_i) $$
!   $$ w(x) = (1-x^2)^{\lambda-1/2} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGaussRadauQuadrature_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGaussRadauQuadrature_test_2.F90)
!
! See also: [[UltrasphericalJacobiRadauMatrix]],
! [[UltrasphericalQuadrature]]

INTERFACE
  MODULE SUBROUTINE UltrasphericalGaussRadauQuadrature(a, n, lambda, pt, wt)
    REAL(DFP), INTENT(IN) :: a
    !! the fixed end point, either -1 or +1
    INTEGER(I4B), INTENT(IN) :: n
    !! the rule has `n+1` nodes, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature nodes, the size must be `n+1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, the size must be `n+1`
  END SUBROUTINE UltrasphericalGaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                          UltrasphericalJacobiLobattoMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the Gauss Lobatto Jacobi matrix of the ultraspherical family.
!
! Builds the symmetric tridiagonal Jacobi matrix with `n+2` rows.
! Its eigenvalues are the `n+2` Gauss Lobatto nodes.
! The routine writes the diagonal to `D` and the off diagonal to `E`.
! The routine changes the last diagonal and off diagonal entries.
! This makes both end points, -1 and +1, nodes.
!
! If `alphaCoeff` and `betaCoeff` are present, the routine also returns
! the monic recurrence coefficients of the Gauss rule with `n+1` nodes.
! If `n < 0`, the routine returns without writing anything.
!
! Formula:
!   $$ J_{i,i} = \alpha_{i-1}, \quad J_{i,i+1} = \sqrt{\beta_i} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalJacobiLobattoMatrix_test_1.F90)
!
! See also: [[UltrasphericalGaussLobattoQuadrature]],
! [[UltrasphericalJacobiMatrix]]

INTERFACE
  MODULE PURE SUBROUTINE UltrasphericalJacobiLobattoMatrix(n, lambda, D, E, &
    & alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! the matrix has `n+2` rows, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size at least `n+2`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size at least `n+1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! monic recurrence coefficients `alpha`, indices `0` to `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! monic recurrence coefficients `beta`, indices `0` to `n`
  END SUBROUTINE UltrasphericalJacobiLobattoMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                      UltrasphericalGaussLobattoQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the Gauss Lobatto quadrature nodes and weights.
!
! Computes the `n+2` nodes and weights of the Gauss Lobatto rule.
! The end points -1 and +1 are nodes.
! The nodes are in increasing order.
! Each weight in `wt` belongs to the node with the same index in `pt`.
! The weights include `w(x)`, so their sum is the integral of `w(x)`
! over `[-1, 1]`.
!
! The rule integrates polynomials of degree up to `2n+1` exactly.
!
! Formula:
!   $$ \int_{-1}^{1} f(x)\,w(x)\,dx \approx \sum_i w_i f(x_i) $$
!   $$ w(x) = (1-x^2)^{\lambda-1/2} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGaussLobattoQuadrature_test_1.F90)
!
! See also: [[UltrasphericalJacobiLobattoMatrix]],
! [[UltrasphericalQuadrature]]

INTERFACE
  MODULE SUBROUTINE UltrasphericalGaussLobattoQuadrature(n, lambda, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! the rule has `n+2` nodes, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature nodes, the size must be `n+2`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, the size must be `n+2`
  END SUBROUTINE UltrasphericalGaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                        UltrasphericalZeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the zeros of the ultraspherical polynomial of degree n.
!
! Returns the `n` zeros of the polynomial of degree `n`.
! The zeros are in increasing order.
! They are also the nodes of the Gauss rule with `n` points.
!
! Returns:
!   ans : REAL(DFP)(n) - the zeros, in increasing order
!
! Formula:
!   $$ C_n^{(\lambda)}(z_i) = 0, \quad i = 1, \dots, n $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalZeros_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalZeros_test_2.F90)
!
! See also: [[UltrasphericalGaussQuadrature]]

INTERFACE
  MODULE FUNCTION UltrasphericalZeros(n, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 1`
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP) :: ans(n)
    !! the zeros, in increasing order
  END FUNCTION UltrasphericalZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                  UltrasphericalQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the nodes and weights of a chosen quadrature rule.
!
! Computes `n` quadrature nodes and weights.
! The argument `quadType` selects the rule.
! It is one of `Gauss`, `GaussRadauLeft`, `GaussRadauRight`,
! `GaussRadau` or `GaussLobatto`, all from `GlobalData`.
! `GaussRadau` is the same as `GaussRadauLeft`.
! For any other value, the routine prints an error with `ErrorMsg` and
! sets `pt` and `wt` to zero.
!
! The nodes are in increasing order.
! Each weight in `wt` belongs to the node with the same index in `pt`.
! The weights include the weight function `w(x)`.
!
! If `onlyInside` is false, the rule has exactly `n` nodes.
! This includes the fixed end points of the Radau and Lobatto rules.
! A Radau rule with `n = 1` has the end point as its only node, with
! the integral of `w(x)` as its weight.
! The Lobatto rule needs `n >= 2`. With `n < 2`, the routine prints an
! error and sets `pt` and `wt` to zero.
!
! If `onlyInside` is true, the routine returns `n` interior nodes.
! For the Radau rule, it computes `n+1` nodes and drops the end point.
! For the Lobatto rule, it computes `n+2` nodes and drops both end points.
! This option has no effect on the `Gauss` rule.
! The argument `wt` is optional for every rule.
!
! Changes:
! - 2026-12-09: an unsupported `quadType` and the Lobatto rule with
!   `n < 2` give an error and zero output. A Radau rule with `n = 1`
!   gives the one point rule. Before, the results were undefined.
!
! Formula:
!   $$ \int_{-1}^{1} f(x)\,w(x)\,dx \approx \sum_i w_i f(x_i) $$
!   $$ w(x) = (1-x^2)^{\lambda-1/2} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalQuadrature_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalQuadrature_test_2.F90)
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalQuadrature_test_3.F90)
!   `onlyInside` without `wt`
! - [test 4](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalQuadrature_test_4.F90)
!   one point Radau rule, Lobatto with `n = 1` and an unsupported
!   `quadType`
!
! See also: [[UltrasphericalGaussQuadrature]],
! [[UltrasphericalGaussRadauQuadrature]],
! [[UltrasphericalGaussLobattoQuadrature]]

INTERFACE
  MODULE SUBROUTINE UltrasphericalQuadrature(n, lambda, pt, wt, &
    & quadType, onlyInside)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of quadrature nodes to return
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(OUT) :: pt(n)
    !! quadrature nodes
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! type of the rule: `Gauss`, `GaussRadauLeft`, `GaussRadauRight`,
    !! `GaussRadau` or `GaussLobatto`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyInside
    !! if true, the end points are not returned; default is false
  END SUBROUTINE UltrasphericalQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                        UltrasphericalEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an ultraspherical polynomial at one point.
!
! Evaluates the polynomial of degree `n` at the point `x`.
! The normalization is `C_0 = 1` and `C_1 = 2 * lambda * x`.
! If `n < 0`, the result is zero.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$ (k+1)\,C_{k+1} = 2(k+\lambda)\,x\,C_k
!   - (2\lambda+k-1)\,C_{k-1} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEval_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEval_test_2.F90)
!
! See also: [[UltrasphericalEvalAll]], [[UltrasphericalGradientEval]]

INTERFACE UltrasphericalEval
  MODULE PURE FUNCTION UltrasphericalEval1(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! value of the polynomial at `x`
  END FUNCTION UltrasphericalEval1
END INTERFACE UltrasphericalEval

!----------------------------------------------------------------------------
!                                                          UltrasphericalEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an ultraspherical polynomial at many points.
!
! Evaluates the polynomial of degree `n` at each point of `x`.
! The normalization is `C_0 = 1` and `C_1 = 2 * lambda * x`.
! If `n < 0`, every result is zero.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - values of the polynomial at the points `x`
!
! Formula:
!   $$ (k+1)\,C_{k+1} = 2(k+\lambda)\,x\,C_k
!   - (2\lambda+k-1)\,C_{k-1} $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEval_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEval_test_2.F90)
!
! See also: [[UltrasphericalEvalAll]], [[UltrasphericalGradientEval]]

INTERFACE UltrasphericalEval
  MODULE PURE FUNCTION UltrasphericalEval2(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial
    REAL(DFP), INTENT(IN) :: lambda
    !! lambda should be greater than -0.5
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! values of the polynomial at the points `x`
  END FUNCTION UltrasphericalEval2
END INTERFACE UltrasphericalEval

!----------------------------------------------------------------------------
!                                                      UltrasphericalEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials of degrees 0 to n at one point.
!
! Returns a vector of the ultraspherical polynomials of degree 0 to `n`
! at the point `x`.
! Entry `j+1` holds the polynomial of degree `j`.
! Use `n >= 0`.
!
! Returns:
!   ans : REAL(DFP) - vector of size `n+1`
!
! Formula:
!   $$ ans_{j+1} = p_j(x), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalAll_test_2.F90)
!
! See also: [[UltrasphericalEvalAll1_]], [[UltrasphericalEvalAll2]]

INTERFACE UltrasphericalEvalAll
  MODULE PURE FUNCTION UltrasphericalEvalAll1(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(n + 1)
    !! values, `ans(j+1)` is the degree `j` polynomial at `x`
  END FUNCTION UltrasphericalEvalAll1
END INTERFACE UltrasphericalEvalAll

!----------------------------------------------------------------------------
!                                                      UltrasphericalEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials of degrees 0 to n at one point.
!
! Fills a preallocated vector with the ultraspherical polynomials of
! degree 0 to `n` at the point `x`.
! Entry `j+1` holds the polynomial of degree `j`.
! The routine writes only the leading `tsize` entries of `ans`.
! If `n < 0`, it sets `tsize` to zero and writes nothing.
!
! @note
! `ans` must have at least `n+1` entries.
! @endnote
!
! Formula:
!   $$ ans_{j+1} = p_j(x), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalAll__test_2.F90)
!
! See also: [[UltrasphericalEvalAll1]], [[UltrasphericalEvalAll2_]]

INTERFACE UltrasphericalEvalAll_
  MODULE PURE SUBROUTINE UltrasphericalEvalAll1_(n, lambda, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! polynomial values in `ans(1:n+1)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `n+1`
  END SUBROUTINE UltrasphericalEvalAll1_
END INTERFACE UltrasphericalEvalAll_

!----------------------------------------------------------------------------
!                                                      UltrasphericalEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials of degrees 0 to n at many points.
!
! Returns a matrix of the ultraspherical polynomials of degree 0 to `n`.
! Each row belongs to one point of `x`.
! Column `j+1` holds the polynomial of degree `j`.
! Use `n >= 0`.
!
! Returns:
!   ans : REAL(DFP) - matrix of size `SIZE(x)` by `n+1`
!
! Formula:
!   $$ ans_{i,j+1} = p_j(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalAll_test_1.F90)
!
! See also: [[UltrasphericalEvalAll2_]], [[UltrasphericalEvalAll1]]

INTERFACE UltrasphericalEvalAll
  MODULE PURE FUNCTION UltrasphericalEvalAll2(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! values, `ans(i, j+1)` is the degree `j` polynomial at `x(i)`
  END FUNCTION UltrasphericalEvalAll2
END INTERFACE UltrasphericalEvalAll

!----------------------------------------------------------------------------
!                                                      UltrasphericalEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials of degrees 0 to n at many points.
!
! Fills a preallocated matrix with the ultraspherical polynomials of
! degree 0 to `n`.
! Each row belongs to one point of `x`.
! Column `j+1` holds the polynomial of degree `j`.
! The routine writes only the leading `nrow` rows and `ncol` columns.
! Other entries of `ans` keep their values.
! If `n < 0`, it sets `nrow` and `ncol` to zero and writes nothing else.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n+1` columns.
! @endnote
!
! Changes:
!   2026-12-08: Entries outside the leading block keep their values.
!   Before, the routine set the whole of `ans` to zero.
!
! Formula:
!   $$ ans_{i,j+1} = p_j(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalAll__test_1.F90)
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalAll__test_3.F90)
!   checks that entries outside the leading block keep their values
!
! See also: [[UltrasphericalEvalAll2]], [[UltrasphericalEvalAll1_]]

INTERFACE UltrasphericalEvalAll_
 MODULE PURE SUBROUTINE UltrasphericalEvalAll2_(n, lambda, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! polynomial values in `ans(1:SIZE(x), 1:n+1)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, `SIZE(x)`, and columns written, `n+1`
  END SUBROUTINE UltrasphericalEvalAll2_
END INTERFACE UltrasphericalEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of degrees 0 to n at one point.
!
! Returns a vector of the derivatives of the ultraspherical polynomials
! of degree 0 to `n` at the point `x`.
! Entry `j+1` holds the derivative of degree `j`.
! Use `n >= 0`.
!
! Returns:
!   ans : REAL(DFP) - vector of size `n+1`
!
! Formula:
!   $$ ans_{j+1} = p_j'(x), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalAll_test_2.F90)
!
! See also: [[UltrasphericalGradientEvalAll1_]],
! [[UltrasphericalGradientEvalAll2]]

INTERFACE UltrasphericalGradientEvalAll
  MODULE PURE FUNCTION UltrasphericalGradientEvalAll1(n, lambda, x) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! derivatives, `ans(j+1)` is the degree `j` derivative at `x`
  END FUNCTION UltrasphericalGradientEvalAll1
END INTERFACE UltrasphericalGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of degrees 0 to n at one point.
!
! Fills a preallocated vector with the derivatives of the ultraspherical
! polynomials of degree 0 to `n` at the point `x`.
! Entry `j+1` holds the derivative of degree `j`.
! The routine writes only the leading `tsize` entries of `ans`.
! If `n < 0`, it sets `tsize` to zero and writes nothing.
!
! @note
! `ans` must have at least `n+1` entries.
! @endnote
!
! Formula:
!   $$ ans_{j+1} = p_j'(x), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalAll__test_2.F90)
!
! See also: [[UltrasphericalGradientEvalAll1]],
! [[UltrasphericalGradientEvalAll2_]]

INTERFACE UltrasphericalGradientEvalAll_
  MODULE PURE SUBROUTINE UltrasphericalGradientEvalAll1_(n, lambda, x, ans, &
                                                         tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! derivative values in `ans(1:n+1)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `n+1`
  END SUBROUTINE UltrasphericalGradientEvalAll1_
END INTERFACE UltrasphericalGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of degrees 0 to n at many points.
!
! Returns a matrix of the derivatives of the ultraspherical polynomials
! of degree 0 to `n`.
! Each row belongs to one point of `x`.
! Column `j+1` holds the derivative of degree `j`.
! Use `n >= 0`.
!
! Returns:
!   ans : REAL(DFP) - matrix of size `SIZE(x)` by `n+1`
!
! Formula:
!   $$ ans_{i,j+1} = p_j'(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalAll_test_1.F90)
!
! See also: [[UltrasphericalGradientEvalAll2_]],
! [[UltrasphericalGradientEvalAll1]]

INTERFACE UltrasphericalGradientEvalAll
  MODULE PURE FUNCTION UltrasphericalGradientEvalAll2(n, lambda, x) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! derivatives, `ans(i, j+1)` is the degree `j` derivative at `x(i)`
  END FUNCTION UltrasphericalGradientEvalAll2
END INTERFACE UltrasphericalGradientEvalAll

!----------------------------------------------------------------------------
!                                             UltraSphericalGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of degrees 0 to n at many points.
!
! Fills a preallocated matrix with the derivatives of the ultraspherical
! polynomials of degree 0 to `n`.
! Each row belongs to one point of `x`.
! Column `j+1` holds the derivative of degree `j`.
! The routine writes only the leading `nrow` rows and `ncol` columns of
! `ans`.
! If `n < 0`, it sets `nrow` and `ncol` to zero and writes nothing.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n+1` columns.
! @endnote
!
! Formula:
!   $$ ans_{i,j+1} = p_j'(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalAll__test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalAll__test_2.F90)
!
! See also: [[UltrasphericalGradientEvalAll2]],
! [[UltrasphericalGradientEvalAll1_]]

INTERFACE UltrasphericalGradientEvalAll_
  MODULE PURE SUBROUTINE UltrasphericalGradientEvalAll2_(n, lambda, x, ans, &
                                                         nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! derivative values in `ans(1:SIZE(x), 1:n+1)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written, `SIZE(x)`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, `n+1`
  END SUBROUTINE UltrasphericalGradientEvalAll2_
END INTERFACE UltrasphericalGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of one polynomial at one point.
!
! Returns the derivative of the ultraspherical polynomial of degree `n`
! at the point `x`.
! The result is zero for `n <= 0`.
!
! Returns:
!   ans : REAL(DFP) - derivative value
!
! Formula:
!   $$ ans = p_n'(x) $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEval_test_1.F90)
!
! See also: [[UltrasphericalGradientEval2]],
! [[UltrasphericalGradientEvalAll1]]

INTERFACE UltrasphericalGradientEval
  MODULE PURE FUNCTION UltrasphericalGradientEval1(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! derivative of degree `n` at `x`
  END FUNCTION UltrasphericalGradientEval1
END INTERFACE UltrasphericalGradientEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of one polynomial at many points.
!
! Returns the derivative of the ultraspherical polynomial of degree `n`
! at each point of `x`.
! The result has one entry per point.
! The result is zero for `n = 0` and for `n < 0`.
!
! Changes:
! - 2026-12-09: `n < 0` gives zeros. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - derivative values, `ans(i)` at `x(i)`
!
! Formula:
!   $$ ans_i = p_n'(x_i) $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEval_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEval_test_2.F90)
!   negative `n`
!
! See also: [[UltrasphericalGradientEval1]],
! [[UltrasphericalGradientEvalAll2]]

INTERFACE UltrasphericalGradientEval
  MODULE PURE FUNCTION UltrasphericalGradientEval2(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, must be greater than -0.5
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! derivative of degree `n` at each point of `x`
  END FUNCTION UltrasphericalGradientEval2
END INTERFACE UltrasphericalGradientEval

!----------------------------------------------------------------------------
!                                                     UltrasphericalEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an expansion at one point.
!
! Returns the value of the expansion `c_0 p_0 + ... + c_n p_n` at the
! point `x`. The coefficient `c_j` is `coeff(j)`.
!
! Returns:
!   ans : REAL(DFP) - expansion value at `x`
!
! Formula:
! $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalSum_test_2.F90)
!
! See also: [[UltrasphericalEvalSum2]]

INTERFACE UltrasphericalEvalSum
  MODULE PURE FUNCTION UltrasphericalEvalSum1(n, lambda, x, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! expansion coefficients, `n+1` values indexed from zero
    REAL(DFP) :: ans
    !! expansion value at `x`
  END FUNCTION UltrasphericalEvalSum1
END INTERFACE UltrasphericalEvalSum

!----------------------------------------------------------------------------
!                                                      UltrasphericalEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an expansion at many points.
!
! Returns the value of the expansion `c_0 p_0 + ... + c_n p_n` at every
! point of `x`. The coefficient `c_j` is `coeff(j)`.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - expansion values at the points `x`
!
! Formula:
! $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalSum_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalEvalSum_test_2.F90)
!
! See also: [[UltrasphericalEvalSum1]]

INTERFACE UltrasphericalEvalSum
  MODULE PURE FUNCTION UltrasphericalEvalSum2(n, lambda, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! expansion coefficients, `n+1` values indexed from zero
    REAL(DFP) :: ans(SIZE(x))
    !! expansion values at the points `x`
  END FUNCTION UltrasphericalEvalSum2
END INTERFACE UltrasphericalEvalSum

!----------------------------------------------------------------------------
!                                             UltrasphericalGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of an expansion at one point.
!
! Returns the first derivative of the sum of `coeff(j)` times the
! polynomial of degree `j`, for `j` from 0 to `n`. The routine evaluates
! it at the point `x`.
!
! Returns:
!   ans : REAL(DFP) - derivative value at `x`
!
! Formula:
!   $$ y(x) = \sum_{j=0}^{n} c_j \frac{d p_j}{dx}(x) $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalSum_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalSum_test_2.F90)
!   with first and kth derivatives
!
! See also: [[UltrasphericalEvalSum]]

INTERFACE UltrasphericalGradientEvalSum
  MODULE PURE FUNCTION UltrasphericalGradientEvalSum1(n, lambda, x, &
    &  coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` belongs to degree `j`
    REAL(DFP) :: ans
    !! derivative value at `x`
  END FUNCTION UltrasphericalGradientEvalSum1
END INTERFACE UltrasphericalGradientEvalSum

!----------------------------------------------------------------------------
!                                              UltrasphericalGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of an expansion at many points.
!
! Returns the first derivative of the sum of `coeff(j)` times the
! polynomial of degree `j`, for `j` from 0 to `n`. The routine evaluates
! it at every point of `x`.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - derivative value at each point of `x`
!
! Formula:
!   $$ y(x) = \sum_{j=0}^{n} c_j \frac{d p_j}{dx}(x) $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalSum_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalSum_test_2.F90)
!   with first and kth derivatives
!
! See also: [[UltrasphericalEvalSum]]

INTERFACE UltrasphericalGradientEvalSum
  MODULE PURE FUNCTION UltrasphericalGradientEvalSum2(n, lambda, x, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` belongs to degree `j`
    REAL(DFP) :: ans(SIZE(x))
    !! derivative value at each point of `x`
  END FUNCTION UltrasphericalGradientEvalSum2
END INTERFACE UltrasphericalGradientEvalSum

!----------------------------------------------------------------------------
!                                              UltrasphericalGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the kth derivative of an expansion at one point.
!
! Returns the kth derivative of the sum of `coeff(j)` times the
! polynomial of degree `j`, for `j` from 0 to `n`. The routine evaluates
! it at the point `x`.
!
! If `k` is zero, the result is the expansion itself.
! If `k` is larger than `n`, the result is zero.
!
! Returns:
!   ans : REAL(DFP) - derivative value at `x`
!
! Formula:
!   $$ y(x) = \sum_{j=0}^{n} c_j \frac{d^k p_j}{dx^k}(x) $$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalSum_test_2.F90)
!   with first and kth derivatives
!
! See also: [[UltrasphericalEvalSum]]

INTERFACE UltrasphericalGradientEvalSum
  MODULE PURE FUNCTION UltrasphericalGradientEvalSum3(n, lambda, x, &
    & coeff, k) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` belongs to degree `j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative, `k >= 0`
    REAL(DFP) :: ans
    !! derivative value at `x`
  END FUNCTION UltrasphericalGradientEvalSum3
END INTERFACE UltrasphericalGradientEvalSum

!----------------------------------------------------------------------------
!                                             UltrasphericalGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the kth derivative of an expansion at many points.
!
! Returns the kth derivative of the sum of `coeff(j)` times the
! polynomial of degree `j`, for `j` from 0 to `n`. The routine evaluates
! it at every point of `x`.
!
! If `k` is zero, the result is the expansion itself.
! If `k` is larger than `n`, the result is zero.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - derivative value at each point of `x`
!
! Formula:
!   $$ y(x) = \sum_{j=0}^{n} c_j \frac{d^k p_j}{dx^k}(x) $$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientEvalSum_test_2.F90)
!   with first and kth derivatives
!
! See also: [[UltrasphericalEvalSum]]

INTERFACE UltrasphericalGradientEvalSum
  MODULE PURE FUNCTION UltrasphericalGradientEvalSum4(n, lambda, x, &
    &  coeff, k) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` belongs to degree `j`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative, `k >= 0`
    REAL(DFP) :: ans(SIZE(x))
    !! derivative value at each point of `x`
  END FUNCTION UltrasphericalGradientEvalSum4
END INTERFACE UltrasphericalGradientEvalSum

!----------------------------------------------------------------------------
!                                                  UltrasphericalTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from nodal values and quadrature.
!
! Returns the modal coefficients of the polynomials of degree 0 to `n`.
! The input `coeff` holds the function values at the quadrature nodes
! `x`, not modal coefficients.
!
! If `quadType` is `GaussLobatto`, the highest coefficient uses a
! corrected squared norm.
!
! Returns:
!   ans : REAL(DFP)(0:n) - modal coefficients, `ans(j)` for degree `j`
!
! Formula:
!   $$ c_j = \frac{1}{h_j}\sum_{k} w_k f_k p_j(x_k) $$
!   Here `f_k` is `coeff(k)`, and `h_j` is the squared norm of `p_j`.
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform_test_1.F90)
!
! See also: [[UltrasphericalTransform_]], [[UltrasphericalQuadrature]]

INTERFACE UltrasphericalTransform
  MODULE PURE FUNCTION UltrasphericalTransform1(n, lambda, coeff, x, w, &
    &  quadType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! function values at the quadrature nodes
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature nodes
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients
  END FUNCTION UltrasphericalTransform1
END INTERFACE UltrasphericalTransform

!----------------------------------------------------------------------------
!                                                   UltrasphericalTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from nodal values and quadrature.
!
! Projects the nodal values `coeff` onto the polynomials of degree 0 to
! `n`. The nodal values are the function values at the quadrature nodes
! `x`. The routine evaluates the polynomials at `x` itself.
!
! The number of nodes is the size of `coeff`. It can be larger than
! `n+1`. The arrays `x` and `w` must have the same size as `coeff`.
!
! For a Gauss Lobatto rule with exactly `n+1` nodes, the routine corrects
! the squared norm of the highest degree. The coefficient `ans(n)` then
! uses this corrected norm.
!
! The routine evaluates the polynomials at `x` and then calls
! [[UltrasphericalTransform_]] with the stored values.
!
! The routine writes `ans(0:n)` and sets `tsize` to `n+1`.
!
! Formula:
!   $$ c_j = \frac{1}{h_j}\sum_{k} w_k f_k p_j(x_k) $$
!   Here `f_k` is `coeff(k)`, and `h_j` is the squared norm of `p_j`.
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform__test_1.F90)
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform__test_3.F90)
!   with nodal values at Gauss nodes
! - [test 4](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform__test_4.F90)
!   with nodal values at Gauss Lobatto nodes
!
! See also: [[UltrasphericalTransform]], [[UltrasphericalQuadrature]]

INTERFACE UltrasphericalTransform_
  MODULE PURE SUBROUTINE UltrasphericalTransform1_(n, lambda, coeff, x, w, &
                                                   quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature nodes
    REAL(DFP), INTENT(IN) :: x(0:)
    !! quadrature nodes
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, the routine writes `ans(0:n)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`, equal to `n + 1`
  END SUBROUTINE UltrasphericalTransform1_
END INTERFACE UltrasphericalTransform_

!----------------------------------------------------------------------------
!                                                   UltrasphericalTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from nodal values and stored basis.
!
! Projects the nodal values `coeff` onto the polynomials of degree 0 to
! `n`. The caller supplies the polynomial values at the nodes in `PP`,
! for example from [[UltrasphericalEvalAll]]. The routine then does not
! evaluate the polynomials again.
!
! The number of nodes can be larger than `n+1`.
!
! For a Gauss Lobatto rule with exactly `n+1` nodes, the routine corrects
! the squared norm of the highest degree. The coefficient `ans(n)` then
! uses this corrected norm.
!
! The routine writes `ans(0:n)` and sets `tsize` to `n+1`.
!
! Formula:
!   $$ c_j = \frac{1}{h_j}\sum_{k} w_k f_k P_{kj} $$
!   Here `f_k` is `coeff(k)`, `P_{kj}` is `PP(k, j)`, and `h_j` is the
!   squared norm of the polynomial of degree `j`.
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform__test_2.F90)
!   with stored basis values
!
! See also: [[UltrasphericalTransform_]], [[UltrasphericalEvalAll]]

INTERFACE UltrasphericalTransform_
  MODULE PURE SUBROUTINE UltrasphericalTransform4_(n, lambda, coeff, PP, w, &
                                                   quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature nodes
    !! the size is the number of nodes
    REAL(DFP), INTENT(IN) :: PP(0:, 0:)
    !! polynomial values at the nodes
    !! the rows are the nodes, the columns are the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights
    !! the size is the number of nodes
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, the routine writes `ans(0:n)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`, equal to `n + 1`
  END SUBROUTINE UltrasphericalTransform4_
END INTERFACE UltrasphericalTransform_

!----------------------------------------------------------------------------
!                                                   UltrasphericalTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients of a function given as a callback.
!
! Returns the modal coefficients of the function `f` on the interval
! `[x1, x2]`. The coefficients belong to the polynomials of degree 0
! to `n`.
!
! The function does three steps.
!
! 1. It builds `n+1` quadrature nodes of type `quadType` on `[-1, 1]`.
! 2. It maps the nodes to `[x1, x2]` and samples `f` at the mapped nodes.
! 3. It projects the samples onto the polynomials.
!
! The node `-1` maps to `x1`, and the node `1` maps to `x2`.
!
! Returns:
!   ans : REAL(DFP)(0:n) - modal coefficients, `ans(j)` for degree `j`
!
! Formula:
!   $$ c_j = \frac{1}{h_j}\sum_{k} w_k f(x_k) p_j(t_k) $$
!   Here `t_k` and `w_k` are the nodes and weights on `[-1, 1]`, `x_k` is
!   the mapped node, and `h_j` is the squared norm of `p_j`.
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform_test_2.F90)
!   with a user function
!
! See also: [[UltrasphericalTransform_]], [[UltrasphericalQuadrature]]

INTERFACE UltrasphericalTransform
  MODULE FUNCTION UltrasphericalTransform3(n, lambda, f, quadType, x1, x2) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5` and `lambda /= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function to project, called once for each node
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left and right end points of the interval of `f`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients
  END FUNCTION UltrasphericalTransform3
END INTERFACE UltrasphericalTransform

!----------------------------------------------------------------------------
!                                                    UltrasphericalTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients of a function given as a callback.
!
! Computes the `n+1` modal coefficients of the function `f` on the
! interval from `x1` to `x2`. It does not allocate `ans`.
!
! The routine works in these steps.
!
! 1. It builds the `n+1` quadrature nodes of the rule `quadType` on
!    the reference interval `[-1, 1]`.
! 2. It maps the nodes linearly onto `[x1, x2]`.
! 3. It evaluates `f` at the mapped nodes.
! 4. It projects the sampled values onto the polynomial basis.
!
! The coefficients belong to the basis on the reference interval.
!
! @note
! `f` must be associated before the call.
! @endnote
!
! Formula:
! $$M c=b,\quad M_{ij}=\int p_i p_j w\,dx,\quad b_j=\sum_k w_k f_k p_j(x_k)$$
!
! Examples
!
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalTransform__test_3.F90)

INTERFACE UltrasphericalTransform_
  MODULE SUBROUTINE UltrasphericalTransform3_(n, lambda, f, quadType, &
                                              x1, x2, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable, called at the mapped nodes
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left and right end points of the interval of `f`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, written to `ans(0:n)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n+1`
  END SUBROUTINE UltrasphericalTransform3_
END INTERFACE UltrasphericalTransform_

!----------------------------------------------------------------------------
!                                                 UltrasphericalInvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an expansion from its modal coefficients at one point.
!
! Returns the value of the expansion at the point `x`. The coefficients
! `coeff(0:n)` multiply the polynomials of degree `0` to `n`.
!
! Returns:
!   ans : REAL(DFP) - expansion value at `x`
!
! Formula:
! $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalInvTransform_test_2.F90)
!
! See also: [[UltrasphericalEvalSum]], [[UltrasphericalTransform]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalInvTransform1(n, lambda, coeff, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `n+1` values indexed from zero
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point in `[-1, 1]`
    REAL(DFP) :: ans
    !! expansion value at `x`
  END FUNCTION UltrasphericalInvTransform1
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an expansion from its modal coefficients at one point.
!
! Generic name for [[UltrasphericalInvTransform1]]. It returns the value
! of the expansion at a single point.
!
! See also: [[UltrasphericalInvTransform1]]

INTERFACE UltrasphericalInvTransform
  MODULE PROCEDURE UltrasphericalInvTransform1
END INTERFACE UltrasphericalInvTransform

!----------------------------------------------------------------------------
!                                                 UltrasphericalInvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an expansion from its modal coefficients at many points.
!
! Returns the value of the expansion at every point of `x`. The
! coefficients `coeff(0:n)` multiply the polynomials of degree `0` to `n`.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - expansion values at the points `x`
!
! Formula:
! $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalInvTransform_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalInvTransform_test_2.F90)
!
! See also: [[UltrasphericalEvalSum]], [[UltrasphericalTransform]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalInvTransform2(n, lambda, coeff, x) &
        & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `n+1` values indexed from zero
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points in `[-1, 1]`
    REAL(DFP) :: ans(SIZE(x))
    !! expansion values at the points `x`
  END FUNCTION UltrasphericalInvTransform2
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate an expansion from its modal coefficients at many points.
!
! Generic name for [[UltrasphericalInvTransform2]]. It returns the values
! of the expansion at an array of points.
!
! See also: [[UltrasphericalInvTransform2]]

INTERFACE UltrasphericalInvTransform
  MODULE PROCEDURE UltrasphericalInvTransform2
END INTERFACE UltrasphericalInvTransform

!----------------------------------------------------------------------------
!                                               UltrasphericalGradientCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Differentiate modal coefficients in the same family.
!
! Takes the modal coefficients `coeff` of an expansion. Returns the
! modal coefficients of its first derivative in the same polynomial
! basis.
!
! The result has `n+1` entries. The last entry, `ans(n)`, is always zero,
! because differentiation lowers the degree.
!
! Returns:
!   ans : REAL(DFP)(0:n) - modal coefficients of the derivative
!
! Formula:
! $$\sum_{j=0}^{n}d_j p_j(x)=\sum_{j=0}^{n}c_j p_j'(x)$$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalGradientCoeff_test_1.F90)
!
! See also: [[UltrasphericalTransform]]

INTERFACE
  MODULE PURE FUNCTION UltrasphericalGradientCoeff1(n, lambda, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients of the expansion, for example from
    !! [[UltrasphericalTransform]]
    REAL(DFP) :: ans(0:n)
    !! modal coefficients of the derivative
  END FUNCTION UltrasphericalGradientCoeff1
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Differentiate modal coefficients in the same family.
!
! Generic name for [[UltrasphericalGradientCoeff1]]. It converts the
! modal coefficients of an expansion into the modal coefficients of its
! first derivative.
!
! See also: [[UltrasphericalGradientCoeff1]]

INTERFACE UltrasphericalGradientCoeff
  MODULE PROCEDURE UltrasphericalGradientCoeff1
END INTERFACE UltrasphericalGradientCoeff

!----------------------------------------------------------------------------
!                                                     UltrasphericalDMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the nodal first derivative matrix.
!
! Returns the matrix `D` that differentiates a function known at the
! quadrature nodes. Multiplying `D` by the nodal values of a function
! gives the values of its first derivative at the same nodes.
!
! The nodes `x` must be the `n+1` points of the rule selected by
! `quadType`. Keep them in the order the quadrature routine returns them.
!
! Use only `Gauss` or `GaussLobatto`. For any other `quadType`, the
! function returns a zero matrix. It is `PURE`, so it prints no error.
!
! Changes:
! - 2026-12-09: an unsupported `quadType` gives a zero matrix. Before,
!   `ans` was left undefined.
!
! Returns:
!   ans : REAL(DFP)(0:n, 0:n) - nodal derivative matrix
!
! Formula:
! $$f'(x_i)=\sum_{j=0}^{n}D_{ij} f(x_j)$$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatrix_test_1.F90)
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatrix_test_2.F90)
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatrix_test_3.F90)
!   Gauss Lobatto points for several `lambda`
! - [test 4](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatrix_test_4.F90)
!   unsupported `quadType`

INTERFACE
  MODULE PURE FUNCTION UltrasphericalDMatrix1(n, lambda, x, quadType) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! interpolation degree, `n >= 0`; `x` holds `n+1` nodes
    REAL(DFP), INTENT(IN) :: lambda
    !! $\lambda > -0.5, \lambda \ne 0.0$
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature nodes of the rule `quadType`, in returned order
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, `Gauss` or `GaussLobatto`
    REAL(DFP) :: ans(0:n, 0:n)
    !! derivative matrix `D`
  END FUNCTION UltrasphericalDMatrix1
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the nodal first derivative matrix.
!
! Returns the matrix that differentiates a function known at the
! quadrature nodes. The generic name has one specific procedure.
!
! See also: [[UltrasphericalDMatrix1]]

INTERFACE UltrasphericalDMatrix
  MODULE PROCEDURE UltrasphericalDMatrix1
END INTERFACE UltrasphericalDMatrix

!----------------------------------------------------------------------------
!                                                 UltrasphericalDMatEvenOdd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Form even and odd blocks by pairing mirrored columns.
!
! Splits the nodal derivative matrix `D` into an even block `e` and an
! odd block `o`. Each block pairs column `j` with its mirror column
! `n-j`.
!
! The entries are
! `e(i,j) = D(i,j) + D(i,n-j)` and `o(i,j) = D(i,j) - D(i,n-j)`.
!
! For odd `n`, let `m = (n-1)/2`. Both blocks have the shape
! `(0:m, 0:m)`.
!
! For even `n`, let `m = n/2`. The middle node `m` has no mirror pair.
! The even block has the shape `e(0:m-1, 0:m)`; its last column is
! `e(i,m) = D(i,m)`. The odd block has the shape `o(0:m, 0:m-1)`; its
! last row is `o(m,j) = D(m,j) - D(m,n-j)`.
!
! Apply `e` to the nodal values `f(0:m)` of an even function. The
! result is the derivative at the nodes `0` to `m-1`.
! Apply `o` to the nodal values `f(0:m-1)` of an odd function. The
! result is the derivative at the nodes `0` to `m`.
!
! The routine does not set entries outside these shapes.
!
! Formula:
!   $$E_{ij}=D_{ij}+D_{i,n-j},\quad O_{ij}=D_{ij}-D_{i,n-j}$$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatEvenOdd_test_1.F90)
!   odd `n`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatEvenOdd_test_2.F90)
!   even `n`
! - [test 3](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalDMatEvenOdd_test_3.F90)
!   even `n` at Gauss Lobatto points
!
! See also: [[UltrasphericalDMatrix]]

INTERFACE
  MODULE PURE SUBROUTINE UltrasphericalDMatEvenOdd1(n, D, e, o)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: D(0:n, 0:n)
    !! nodal derivative matrix, `n+1` by `n+1`
    REAL(DFP), INTENT(OUT) :: e(0:, 0:)
    !! even block, see the Description for its extent
    REAL(DFP), INTENT(OUT) :: o(0:, 0:)
    !! odd block, see the Description for its extent
  END SUBROUTINE UltrasphericalDMatEvenOdd1
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Form even and odd blocks by pairing mirrored columns.
!
! Splits a nodal derivative matrix into an even and an odd block.
! The generic name has one specific procedure.
!
! See also: [[UltrasphericalDMatEvenOdd1]]

INTERFACE UltrasphericalDMatEvenOdd
  MODULE PROCEDURE UltrasphericalDMatEvenOdd1
END INTERFACE UltrasphericalDMatEvenOdd

!----------------------------------------------------------------------------
!                                             UltrasphericalLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of degrees 0 to `n` at one point.
!
! Returns the second derivatives of the ultraspherical polynomials of
! degrees 0 to `n` at the point `x`.
! The entries of degree 0 and 1 are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP)(1:n+1) - entry `k+1` holds degree `k`
!
! Formula:
!   $$ C_k'' = 2 (k - 1 + \lambda) C_{k-1}' + C_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll_test_1.F90)
!   second derivative from differences of `UltrasphericalGradientEval`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll_test_2.F90)
!   compares with exact values
!
! See also: [[UltrasphericalLaplacianEvalAll1_]]

INTERFACE UltrasphericalLaplacianEvalAll
  MODULE PURE FUNCTION UltrasphericalLaplacianEvalAll1(n, lambda, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! second derivatives of degrees 0 to `n` at `x`
  END FUNCTION UltrasphericalLaplacianEvalAll1
END INTERFACE UltrasphericalLaplacianEvalAll

!----------------------------------------------------------------------------
!                                           UltrashphericalLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of degrees 0 to `n` at one point, into a
!   given vector.
!
! Writes the second derivatives of the ultraspherical polynomials of
! degrees 0 to `n` at the point `x` into `ans(1:tsize)`.
! The entries of degree 0 and 1 are zero.
! The rest of `ans` is not changed.
! If `n < 0`, `tsize` is 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ C_k'' = 2 (k - 1 + \lambda) C_{k-1}' + C_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll__test_1.F90)
!   second derivative from differences of `UltrasphericalGradientEval`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll__test_2.F90)
!   compares with exact values
!
! See also: [[UltrasphericalLaplacianEvalAll1]]

INTERFACE UltrasphericalLaplacianEvalAll_
  MODULE PURE SUBROUTINE UltrasphericalLaplacianEvalAll1_(n, lambda, x, ans, &
                                                          tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! second derivatives, at least `n+1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `n+1`
  END SUBROUTINE UltrasphericalLaplacianEvalAll1_
END INTERFACE UltrasphericalLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                             UltrasphericalLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of degrees 0 to `n` at many points.
!
! Returns the second derivatives of the ultraspherical polynomials of
! degrees 0 to `n` at each point of `x`.
! The columns of degree 0 and 1 are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP)(1:SIZE(x), 1:n+1) - row `i` holds the values at
!   `x(i)`, column `k+1` holds degree `k`
!
! Formula:
!   $$ C_k'' = 2 (k - 1 + \lambda) C_{k-1}' + C_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll_test_1.F90)
!   second derivative from differences of `UltrasphericalGradientEval`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll_test_2.F90)
!   compares with exact values
!
! See also: [[UltrasphericalLaplacianEvalAll2_]]

INTERFACE UltrasphericalLaplacianEvalAll
  MODULE PURE FUNCTION UltrasphericalLaplacianEvalAll2(n, lambda, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! second derivatives of degrees 0 to `n` at each point
  END FUNCTION UltrasphericalLaplacianEvalAll2
END INTERFACE UltrasphericalLaplacianEvalAll

!----------------------------------------------------------------------------
!                                             UltraSphericalLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of degrees 0 to `n` at many points, into
!   a given matrix.
!
! Writes the second derivatives of the ultraspherical polynomials of
! degrees 0 to `n` at each point of `x` into `ans(1:nrow, 1:ncol)`.
! Row `i` belongs to `x(i)`. Column `k+1` belongs to degree `k`.
! The columns of degree 0 and 1 are zero.
! The rest of `ans` is not changed.
! If `n < 0`, `nrow` and `ncol` are 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ C_k'' = 2 (k - 1 + \lambda) C_{k-1}' + C_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll__test_1.F90)
!   second derivative from differences of `UltrasphericalGradientEval`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEvalAll__test_2.F90)
!   compares with exact values
!
! See also: [[UltrasphericalLaplacianEvalAll2]]

INTERFACE UltrasphericalLaplacianEvalAll_
  MODULE PURE SUBROUTINE UltrasphericalLaplacianEvalAll2_(n, lambda, x, ans, &
                                                          nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! second derivatives, at least `SIZE(x)` rows and `n+1` columns
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written, `SIZE(x)`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, `n+1`
  END SUBROUTINE UltrasphericalLaplacianEvalAll2_
END INTERFACE UltrasphericalLaplacianEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the degree `n` polynomial at one point.
!
! Returns the second derivative of the ultraspherical polynomial of
! degree `n` at the point `x`.
! For `n < 2`, the result is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivative at `x`
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEval_test_1.F90)
!   second derivative from differences of `UltrasphericalGradientEval`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEval_test_2.F90)
!   compares with exact values
!
! See also: [[UltrasphericalGradientEval]]

INTERFACE UltrasphericalLaplacianEval
  MODULE PURE FUNCTION UltrasphericalLaplacianEval1(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! second derivative at `x`
  END FUNCTION UltrasphericalLaplacianEval1
END INTERFACE UltrasphericalLaplacianEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the degree `n` polynomial at many points.
!
! Returns the second derivative of the ultraspherical polynomial of
! degree `n` at each point of `x`.
! For `n < 2`, the result is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP)(1:SIZE(x)) - second derivative at each point
!
! Examples
!
! - [test 1](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEval_test_1.F90)
!   second derivative from differences of `UltrasphericalGradientEval`
! - [test 2](|base|UltrasphericalPolynomialUtility/examples/UltrasphericalLaplacianEval_test_2.F90)
!   compares with exact values
!
! See also: [[UltrasphericalGradientEval]]

INTERFACE UltrasphericalLaplacianEval
  MODULE PURE FUNCTION UltrasphericalLaplacianEval2(n, lambda, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: lambda
    !! family parameter, `lambda > -0.5`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! second derivative at each point of `x`
  END FUNCTION UltrasphericalLaplacianEval2
END INTERFACE UltrasphericalLaplacianEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UltrasphericalPolynomialUtility

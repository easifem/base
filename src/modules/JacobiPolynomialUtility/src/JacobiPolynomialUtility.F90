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
! summary: Jacobi polynomial evaluation, quadrature and transforms.
!
! This module collects procedures for the Jacobi polynomials
! $P_n^{(\alpha,\beta)}$ on the interval $[-1, 1]$.
! It covers the following tasks.
!
! 1. Recurrence coefficients, leading coefficients and norms.
! 2. Jacobi matrices and Gauss, Gauss-Radau and Gauss-Lobatto quadrature.
! 3. Values, gradients and Laplacians of the polynomials.
! 4. Forward and inverse Jacobi transforms.
!
! The polynomials use the standard Jacobi normalization. They do not
! have unit norm and they are not monic. The arguments `alpha` and
! `beta` are the parameters of the family. The arrays `alphaCoeff` and
! `betaCoeff` hold the coefficients of the monic three term recurrence.
!
! Procedures whose name ends in `_` fill an array that the caller
! provides.
!
! Formula:
!   The weight function is
!   $$w(x)=(1-x)^\alpha(1+x)^\beta,\quad \alpha,\beta>-1$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEval_test_1.F90)
!   with one polynomial
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEvalAll_test_1.F90)
!   with all polynomials up to a degree

MODULE JacobiPolynomialUtility
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: GetJacobiRecurrenceCoeff
PUBLIC :: GetJacobiRecurrenceCoeff2
PUBLIC :: JacobiAlpha
PUBLIC :: JacobiBeta
PUBLIC :: JacobiLeadingCoeff
PUBLIC :: JacobiLeadingCoeffRatio
PUBLIC :: JacobiNormSQR
PUBLIC :: JacobiNormSQR2
PUBLIC :: JacobiNormSQRRatio
PUBLIC :: JacobiJacobiMatrix
PUBLIC :: JacobiGaussQuadrature
PUBLIC :: JacobiJacobiRadauMatrix
PUBLIC :: JacobiGaussRadauQuadrature
PUBLIC :: JacobiJacobiLobattoMatrix
PUBLIC :: JacobiGaussLobattoQuadrature
PUBLIC :: JacobiZeros
PUBLIC :: JacobiQuadrature
PUBLIC :: JacobiEvalAll
PUBLIC :: JacobiEvalAll_
PUBLIC :: JacobiEval
PUBLIC :: JacobiEvalSum
PUBLIC :: JacobiGradientEval
PUBLIC :: JacobiGradientEvalAll
PUBLIC :: JacobiGradientEvalAll_
PUBLIC :: JacobiGradientEvalSum
PUBLIC :: JacobiLaplacianEval
PUBLIC :: JacobiLaplacianEvalAll
PUBLIC :: JacobiLaplacianEvalAll_
PUBLIC :: JacobiTransform
PUBLIC :: JacobiTransform_
PUBLIC :: JacobiInvTransform
PUBLIC :: JacobiGradientCoeff
PUBLIC :: JacobiDMatrix

!----------------------------------------------------------------------------
!                                                  GetJacobiRecurrenceCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return monic three term recurrence coefficients.
!
! Computes the first `n` coefficients of the monic three term
! recurrence of the Jacobi polynomials. The weight is
! `(1-x)^alpha (1+x)^beta`.
!
! Both outputs start at index 0. `betaCoeff(0)` holds the integral
! of the weight over `[-1, 1]`. It is not a recurrence coefficient.
!
! If `n` is less than 1, the routine returns without setting the
! outputs.
!
! Formula:
!   $$\pi_{j+1}=(x-\alpha_j)\pi_j-\beta_j\pi_{j-1}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/GetJacobiRecurrenceCoeff_test_1.F90)
!
! See also: [[GetJacobiRecurrenceCoeff2]], [[JacobiAlpha]], [[JacobiBeta]]

INTERFACE
  MODULE PURE SUBROUTINE GetJacobiRecurrenceCoeff(n, alpha, beta, &
                                                  alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, `n >= 1`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: alphaCoeff(0:n - 1)
    !! diagonal coefficients `alpha_j`, indexed from zero
    REAL(DFP), INTENT(OUT) :: betaCoeff(0:n - 1)
    !! coefficients `beta_j`, indexed from zero; `betaCoeff(0)` is the
    !! weight integral
  END SUBROUTINE GetJacobiRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetJacobiRecurrenceCoeff2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return standard three term recurrence coefficients.
!
! Computes the first `n` coefficients of the standard three term
! recurrence of the Jacobi polynomials. The polynomial of degree zero
! is 1. The weight is `(1-x)^alpha (1+x)^beta`.
!
! All outputs start at index 0. The recurrence for `A(j)`, `B(j)`
! and `C(j)` gives the polynomial of degree `j+1` from degrees `j`
! and `j-1`.
!
! If `n` is less than 1, the routine returns without setting the
! outputs.
!
! @note
! `C(0)` multiplies a polynomial of degree -1, so the recurrence never
! uses it.
! @endnote
!
! Formula:
!   $$p_{j+1}=(A_j x+B_j)p_j-C_j p_{j-1}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/GetJacobiRecurrenceCoeff2_test_1.F90)
!
! See also: [[GetJacobiRecurrenceCoeff]]

INTERFACE
  MODULE PURE SUBROUTINE GetJacobiRecurrenceCoeff2(n, alpha, beta, &
                                                   A, B, C)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, `n >= 1`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: A(0:n - 1)
    !! multiplier of `x`, indexed from zero
    REAL(DFP), INTENT(OUT) :: B(0:n - 1)
    !! constant term, indexed from zero
    REAL(DFP), INTENT(OUT) :: C(0:n - 1)
    !! multiplier of the previous polynomial, indexed from zero
  END SUBROUTINE GetJacobiRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                               JacobiAlpha
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return a monic recurrence diagonal coefficient.
!
! Returns the coefficient `alpha_n` of the monic three term recurrence
! of the Jacobi polynomials. The weight is `(1-x)^alpha (1+x)^beta`.
!
! The function is elemental, so `n`, `alpha` and `beta` can be arrays.
!
! Returns:
!   ans : REAL(DFP) - the coefficient `alpha_n`
!
! Formula:
!   $$\pi_{n+1}=(x-\alpha_n)\pi_n-\beta_n\pi_{n-1}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiAlpha_test_1.F90)
!
! See also: [[JacobiBeta]], [[GetJacobiRecurrenceCoeff]]

INTERFACE
  MODULE ELEMENTAL PURE FUNCTION JacobiAlpha(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans
    !! the coefficient `alpha_n`
  END FUNCTION JacobiAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                                JacobiBeta
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return a monic recurrence beta coefficient.
!
! Returns the coefficient `beta_n` of the monic three term recurrence
! of the Jacobi polynomials. The weight is `(1-x)^alpha (1+x)^beta`.
!
! For `n = 0`, the result is the integral of the weight over `[-1, 1]`.
! For `n >= 1`, it is the ratio of the squared norms of the monic
! polynomials of degree `n` and `n-1`.
!
! The function is elemental, so `n`, `alpha` and `beta` can be arrays.
!
! Returns:
!   ans : REAL(DFP) - the coefficient `beta_n`
!
! Formula:
!   $$\beta_0=\int_{-1}^{1}w(x)\,dx,\quad
!   \beta_n=\widehat h_n/\widehat h_{n-1}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiBeta_test_1.F90)
!
! See also: [[JacobiAlpha]], [[GetJacobiRecurrenceCoeff]]

INTERFACE
  MODULE ELEMENTAL PURE FUNCTION JacobiBeta(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans
    !! the coefficient `beta_n`
  END FUNCTION JacobiBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                         JacobiLeadingCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficient of the highest power.
!
! Returns the coefficient of `x^n` in the Jacobi polynomial of degree
! `n`. The weight is `(1-x)^alpha (1+x)^beta`.
!
! Returns:
!   ans : REAL(DFP) - the leading coefficient `k_n`
!
! Formula:
!   $$p_n(x)=k_n x^n+\cdots$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLeadingCoeff_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLeadingCoeff_test_2.F90)
!   with `alpha /= beta`, `alpha = beta = -0.5` and a high degree
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiLeadingCoeff_test_3.F90)
!   with `alpha + beta = -1` and degrees up to 150
!
! See also: [[JacobiLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION JacobiLeadingCoeff(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans
    !! the leading coefficient `k_n`
  END FUNCTION JacobiLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                    JacobiLeadingCoeffRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of consecutive leading coefficients.
!
! Returns the ratio of the leading coefficients of the Jacobi
! polynomials of degree `n+1` and `n`. The weight is
! `(1-x)^alpha (1+x)^beta`.
!
! Use it to avoid computing two large leading coefficients separately.
!
! Returns:
!   ans : REAL(DFP) - the ratio `k_{n+1} / k_n`
!
! Formula:
!   $$r_n=k_{n+1}/k_n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLeadingCoeffRatio_test_1.F90)
!
! See also: [[JacobiLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION JacobiLeadingCoeffRatio(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! lower degree of the pair, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans
    !! the ratio `k_{n+1} / k_n`
  END FUNCTION JacobiLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                             JacobiNormSQR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the weighted squared norm.
!
! Returns the squared norm of the Jacobi polynomial of degree `n`.
! The norm uses the weight `(1-x)^alpha (1+x)^beta` on `[-1, 1]`.
!
! Returns:
!   ans : REAL(DFP) - the squared norm `h_n`
!
! Formula:
!   $$h_n=\int_{-1}^{1}p_n(x)^2w(x)\,dx$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiNormSQR_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiNormSQR_test_2.F90)
!   with `alpha /= beta`, `alpha = beta = -0.5` and high degrees
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiNormSQR_test_3.F90)
!   with `alpha + beta = -1` and degree 200
!
! See also: [[JacobiNormSQR2]], [[JacobiNormSQRRatio]]

INTERFACE
  MODULE PURE FUNCTION JacobiNormSQR(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans
    !! the squared norm `h_n`
  END FUNCTION JacobiNormSQR
END INTERFACE

!----------------------------------------------------------------------------
!                                                            JacobiNormSQR2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return weighted squared norms from degree zero through n.
!
! Returns the squared norms of the Jacobi polynomials of degree 0
! to `n`. The weight is `(1-x)^alpha (1+x)^beta` on `[-1, 1]`.
!
! The result starts at index 0. Entry `j` is the squared norm of the
! polynomial of degree `j`.
!
! Returns:
!   ans : REAL(DFP)(0:n) - the squared norms `h_0, ..., h_n`
!
! Formula:
!   $$h_j=\int_{-1}^{1}p_j(x)^2w(x)\,dx,\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiNormSQR2_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiNormSQR2_test_2.F90)
!   with `alpha /= beta`, `alpha = beta = -0.5` and high degrees
!
! See also: [[JacobiNormSQR]], [[JacobiNormSQRRatio]]

INTERFACE
  MODULE PURE FUNCTION JacobiNormSQR2(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans(0:n)
    !! squared norms of the degrees 0 to `n`
  END FUNCTION JacobiNormSQR2
END INTERFACE

!----------------------------------------------------------------------------
!                                                         JacobiNormSQRRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of consecutive squared norms.
!
! Returns the ratio of the squared norms of the Jacobi polynomials of
! degree `n+1` and `n`. The weight is `(1-x)^alpha (1+x)^beta`.
!
! Returns:
!   ans : REAL(DFP) - the ratio `h_{n+1} / h_n`
!
! Formula:
!   $$r_n=h_{n+1}/h_n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiNormSQRRatio_test_1.F90)
!
! See also: [[JacobiNormSQR]], [[JacobiNormSQR2]]

INTERFACE
  MODULE PURE FUNCTION JacobiNormSQRRatio(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! lower degree of the pair, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans
    !! the ratio `h_{n+1} / h_n`
  END FUNCTION JacobiNormSQRRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                      JacobiJacobiMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Gauss Jacobi matrix.
!
! Builds the symmetric tridiagonal matrix of the Jacobi polynomials.
! The matrix comes from the monic recurrence coefficients. Its
! eigenvalues are the Gauss Jacobi nodes. The weight is
! `(1-x)^alpha (1+x)^beta`.
!
! The routine returns the diagonal in `D` and the off diagonal in `E`.
! It can also return the recurrence coefficients.
!
! If `n` is less than 1, the routine returns without setting the
! outputs.
!
! Formula:
!   $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiJacobiMatrix_test_1.F90)
!
! See also: [[GetJacobiRecurrenceCoeff]], [[JacobiGaussQuadrature]]

INTERFACE
  MODULE PURE SUBROUTINE JacobiJacobiMatrix(n, alpha, beta, D, E, &
                                            alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the matrix, `n >= 1`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! monic recurrence coefficients `alpha_j`, indexed from zero;
    !! the active range is `0:n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! monic recurrence coefficients `beta_j`, indexed from zero;
    !! the active range is `0:n-1`; `betaCoeff(0)` is the weight integral
  END SUBROUTINE JacobiJacobiMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                     JacobiGaussQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss quadrature nodes and weights.
!
! Returns the `n` Gauss Jacobi nodes and, optionally, their weights.
! No end point is a node.
!
! The rule integrates against the weight `(1-x)^alpha (1+x)^beta`.
! The weights include this factor. Nodes are in increasing order, and
! `wt(i)` belongs to `pt(i)`.
!
! @note
! The routine needs the LAPACK95 package. Without it, it prints an error
! message and returns no result.
! @endnote
!
! Formula:
!   $$\int_{-1}^{1} f(x)(1-x)^{\alpha}(1+x)^{\beta}\,dx
!     \approx\sum_{i=1}^{n} wt_i f(pt_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGaussQuadrature_test_1.F90)
!
! See also: [[JacobiQuadrature]], [[JacobiJacobiMatrix]]

INTERFACE
  MODULE SUBROUTINE JacobiGaussQuadrature(n, alpha, beta, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes, `n >= 1`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature points, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n`
  END SUBROUTINE JacobiGaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                   JacobiJacobiRadauMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Radau Jacobi matrix.
!
! Builds the symmetric tridiagonal matrix of the Gauss Radau rule.
! Its eigenvalues are the `n+1` Gauss Radau nodes, including the end
! point `a`. The weight is `(1-x)^alpha (1+x)^beta`.
!
! The routine starts from the Gauss Jacobi matrix of size `n`. It then
! adds one row and column for the end point `a`.
!
! If `n = 0`, the matrix has one entry, `D(1) = a`. If `betaCoeff` is
! present, `betaCoeff(0)` gets the weight integral.
! If `n < 0`, the routine returns without setting the outputs.
!
! Changes:
! - 2026-12-09: `n = 0` gives the one point matrix. Before, the routine
!   returned without setting the outputs.
!
! Formula:
!   $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiJacobiRadauMatrix_test_1.F90)
!
! See also: [[JacobiJacobiMatrix]], [[JacobiGaussRadauQuadrature]]

INTERFACE
  MODULE PURE SUBROUTINE JacobiJacobiRadauMatrix(a, n, alpha, beta, D, &
                                                 E, alphaCoeff, betaCoeff)
    REAL(DFP), INTENT(IN) :: a
    !! the end point that is a node, either `-1` or `+1`
    INTEGER(I4B), INTENT(IN) :: n
    !! number of interior nodes, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n+1`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! monic recurrence coefficients `alpha_j`, indexed from zero;
    !! the active range is `0:n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! monic recurrence coefficients `beta_j`, indexed from zero;
    !! the active range is `0:n-1`; `betaCoeff(0)` is the weight integral
  END SUBROUTINE JacobiJacobiRadauMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                JacobiGaussRadauQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss Radau quadrature nodes and weights.
!
! Returns the `n+1` Gauss Radau nodes and, optionally, their weights.
! The end point `a` is a node. The other `n` nodes are inside the
! interval.
!
! The rule integrates against the weight `(1-x)^alpha (1+x)^beta`.
! The weights include this factor. Nodes are in increasing order, and
! `wt(i)` belongs to `pt(i)`.
!
! If `n = 0`, the rule has one point. The node is `a`, and the weight
! is the integral of the weight function.
!
! @note
! For `n >= 1` the routine needs the LAPACK95 package. Without it, it
! prints an error message and returns no result.
! @endnote
!
! Changes:
! - 2026-12-09: `n = 0` gives the one point rule. Before, the result
!   was undefined.
!
! Formula:
!   $$\int_{-1}^{1} f(x)(1-x)^{\alpha}(1+x)^{\beta}\,dx
!     \approx\sum_{i=1}^{n+1} wt_i f(pt_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGaussRadauQuadrature_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGaussRadauQuadrature_test_2.F90)
!   one point rule, `n = 0`
!
! See also: [[JacobiQuadrature]], [[JacobiJacobiRadauMatrix]]

INTERFACE
  MODULE SUBROUTINE JacobiGaussRadauQuadrature(a, n, alpha, beta, pt, wt)
    REAL(DFP), INTENT(IN) :: a
    !! the end point that is a node, either `-1` or `+1`
    INTEGER(I4B), INTENT(IN) :: n
    !! number of interior nodes, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature points, size `n+1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n+1`
  END SUBROUTINE JacobiGaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                 JacobiJacobiLobattoMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Lobatto Jacobi matrix.
!
! Builds the symmetric tridiagonal matrix of the Gauss Lobatto rule.
! Its eigenvalues are the `n+2` Gauss Lobatto nodes, including `-1` and
! `+1`. The weight is `(1-x)^alpha (1+x)^beta`.
!
! The routine starts from the Gauss Jacobi matrix of size `n+1`. It then
! changes the last diagonal and off diagonal entries. This adds the two
! end points.
!
! If `n < 0`, the routine returns without setting the outputs.
!
! For `n = 0`, the last off diagonal entry is
! `E(1) = sqrt(4 (1+alpha) (1+beta)) / (alpha+beta+2)`.
! This form is also valid for `alpha + beta = -1` (Chebyshev weight).
!
! Formula:
!   $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiJacobiLobattoMatrix_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiJacobiLobattoMatrix_test_2.F90)
!   with `alpha /= beta` and `n = 0`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiJacobiLobattoMatrix_test_3.F90)
!   with `n = 0` and `alpha + beta = -1`
!
! See also: [[JacobiJacobiMatrix]], [[JacobiGaussLobattoQuadrature]]

INTERFACE
  MODULE PURE SUBROUTINE JacobiJacobiLobattoMatrix(n, alpha, beta, D, &
                                                   E, alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of interior nodes, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n+2`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n+1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! monic recurrence coefficients `alpha_j`, indexed from zero;
    !! the active range is `0:n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! monic recurrence coefficients `beta_j`, indexed from zero;
    !! the active range is `0:n`; `betaCoeff(0)` is the weight integral
  END SUBROUTINE JacobiJacobiLobattoMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                              JacobiGaussLobattoQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss Lobatto quadrature nodes and weights.
!
! Returns the `n+2` Gauss Lobatto nodes and, optionally, their weights.
! The two end points `-1` and `+1` are nodes. The other `n` nodes are
! inside the interval.
!
! The rule integrates against the weight `(1-x)^alpha (1+x)^beta`.
! The weights include this factor. Nodes are in increasing order, and
! `wt(i)` belongs to `pt(i)`.
!
! If `n < 0`, the routine prints an error with `ErrorMsg` and sets `pt`
! and `wt` to zero.
!
! @note
! The routine needs the LAPACK95 package. Without it, it prints an error
! message and returns no result.
! @endnote
!
! Changes:
! - 2026-12-09: `n < 0` gives an error. Before, the result was
!   undefined.
!
! Formula:
!   $$\int_{-1}^{1} f(x)(1-x)^{\alpha}(1+x)^{\beta}\,dx
!     \approx\sum_{i=1}^{n+2} wt_i f(pt_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGaussLobattoQuadrature_test_1.F90)
!
! See also: [[JacobiQuadrature]], [[JacobiJacobiLobattoMatrix]]

INTERFACE
  MODULE SUBROUTINE JacobiGaussLobattoQuadrature(n, alpha, beta, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of interior nodes, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature points, size `n+2`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n+2`
  END SUBROUTINE JacobiGaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                              JacobiZeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the zeros of the Jacobi polynomial of degree n.
!
! Returns the `n` roots of the Jacobi polynomial of degree `n`, in
! increasing order. They are the Gauss Jacobi nodes.
!
! @note
! The routine needs the LAPACK95 package. Without it, it prints an error
! message and returns no result.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the `n` zeros
!
! Formula:
!   $$P_n^{(\alpha,\beta)}(ans_i)=0,\quad 1\le i\le n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiZeros_test_1.F90)
!
! See also: [[JacobiGaussQuadrature]]

INTERFACE
  MODULE FUNCTION JacobiZeros(n, alpha, beta) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 1`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP) :: ans(n)
    !! zeros of the polynomial
  END FUNCTION JacobiZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                          JacobiQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss, Gauss Radau or Gauss Lobatto nodes and weights.
!
! Returns `n` quadrature points and, optionally, their weights. The rule
! integrates against the weight `(1-x)^alpha (1+x)^beta` on `[-1, 1]`.
! The weights include this factor.
!
! `quadType` selects the rule. Use one of these constants from
! `GlobalData`:
!
! - `Gauss`: no end point is a node.
! - `GaussRadau` or `GaussRadauLeft`: `-1` is a node.
! - `GaussRadauRight`: `+1` is a node.
! - `GaussLobatto`: both `-1` and `+1` are nodes.
!
! Nodes are in increasing order. `wt(i)` belongs to `pt(i)`.
!
! A Radau rule with `n = 1` has the end point as its only node. Its
! weight is the integral of the weight function.
!
! The routine prints an error with `ErrorMsg` and sets `pt` and `wt` to
! zero in two cases: `GaussLobatto` with `n < 2`, and any other
! `quadType`.
!
! @note
! The routine needs the LAPACK95 package. Without it, it prints an error
! message and returns no result.
! @endnote
!
! Changes:
! - 2026-12-09: a Radau rule with `n = 1` gives the one point rule.
!   `GaussLobatto` with `n < 2` and an unsupported `quadType` give an
!   error. Before, the results were undefined.
!
! Formula:
!   $$\int_{-1}^{1} f(x)(1-x)^{\alpha}(1+x)^{\beta}\,dx
!     \approx\sum_{i=1}^{n} wt_i f(pt_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiQuadrature_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiQuadrature_test_2.F90)
!   all four rules
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiQuadrature_test_3.F90)
!   one point Radau rules, `GaussLobatto` with `n = 1` and an
!   unsupported `quadType`
!
! See also: [[JacobiGaussQuadrature]], [[JacobiGaussRadauQuadrature]],
! [[JacobiGaussLobattoQuadrature]]

INTERFACE
  MODULE SUBROUTINE JacobiQuadrature(n, alpha, beta, pt, wt, quadType)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of quadrature points
    !! Gauss: `n >= 1`, the polynomial degree is `n`
    !! GaussRadau, GaussRadauLeft and GaussRadauRight: `n >= 1`
    !! GaussLobatto: `n >= 2`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight
    REAL(DFP), INTENT(OUT) :: pt(n)
    !! quadrature points
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! `Gauss`, `GaussRadau`, `GaussRadauLeft`, `GaussRadauRight` or
    !! `GaussLobatto`
  END SUBROUTINE JacobiQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                             JacobiEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Jacobi polynomials of degree 0 to n at one point.
!
! Returns a vector. Entry `j+1` holds the polynomial of degree `j`.
!
! The polynomials are the standard Jacobi polynomials with weight
! `(1-x)^alpha (1+x)^beta`.
!
! @warning
! If `alpha <= -1` or `beta <= -1`, every entry of the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - vector of size `n+1`
!
! Formula:
!   $$ans_{j+1}=P_j^{(\alpha,\beta)}(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiEvalAll_test_2.F90)
!   with one point and `n = 0`
!
! See also: [[JacobiEvalAll1_]], [[JacobiEvalAll2]]

INTERFACE JacobiEvalAll
  MODULE PURE FUNCTION JacobiEvalAll1(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(n + 1)
    !! polynomial values, `ans(j+1)` is degree `j`
  END FUNCTION JacobiEvalAll1
END INTERFACE JacobiEvalAll

!----------------------------------------------------------------------------
!                                                            JacobiEvalAll1_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Jacobi polynomials of degree 0 to n at one point.
!
! Fills a preallocated vector with the values of the polynomials at `x`.
! Entry `j+1` of `ans` holds the polynomial of degree `j`.
!
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the routine sets
! `tsize` to 0 and leaves `ans` unchanged.
!
! @note
! `ans` must have at least `n+1` entries. The routine does not check this.
! @endnote
!
! Formula:
!   $$ans_{j+1}=P_j^{(\alpha,\beta)}(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiEvalAll__test_2.F90)
!   with one point, larger storage and `n = -1`
!
! See also: [[JacobiEvalAll1]]

INTERFACE JacobiEvalAll_
  MODULE PURE SUBROUTINE JacobiEvalAll1_(n, alpha, beta, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! polynomial values; the active range is `1:n+1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written, `n+1`, or 0 for invalid input
  END SUBROUTINE JacobiEvalAll1_
END INTERFACE JacobiEvalAll_

!----------------------------------------------------------------------------
!                                                             JacobiEvalAll2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Jacobi polynomials of degree 0 to n at many points.
!
! Returns a matrix with one row per point and one column per degree.
! Column `j+1` holds the polynomial of degree `j`.
!
! The polynomials are the standard Jacobi polynomials with weight
! `(1-x)^alpha (1+x)^beta`.
!
! @warning
! If `alpha <= -1` or `beta <= -1`, every entry of the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - matrix of size `SIZE(x)` by `n+1`
!
! Formula:
!   $$ans_{i,j+1}=P_j^{(\alpha,\beta)}(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEvalAll_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiEvalAll_test_2.F90)
!   with `alpha /= beta`
!
! See also: [[JacobiEvalAll1]], [[JacobiEvalAll2_]]

INTERFACE JacobiEvalAll
  MODULE PURE FUNCTION JacobiEvalAll2(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! polynomial values, `ans(i, j+1)` is degree `j` at `x(i)`
  END FUNCTION JacobiEvalAll2
END INTERFACE JacobiEvalAll

!----------------------------------------------------------------------------
!                                                            JacobiEvalAll2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Jacobi polynomials of degree 0 to n at many points.
!
! Fills a preallocated matrix with the values of the polynomials at the
! points `x`. Row `i` belongs to `x(i)`. Column `j+1` holds the
! polynomial of degree `j`.
!
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the routine sets `nrow` and
! `ncol` to 0 and leaves `ans` unchanged.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n+1` columns. The routine
! does not check this.
! @endnote
!
! Formula:
!   $$ans_{i,j+1}=P_j^{(\alpha,\beta)}(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEvalAll__test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiEvalAll__test_2.F90)
!   with larger storage
!
! See also: [[JacobiEvalAll2]]

INTERFACE JacobiEvalAll_
  MODULE PURE SUBROUTINE JacobiEvalAll2_(n, alpha, beta, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! polynomial values; the active range is `1:SIZE(x)` by `1:n+1`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of active rows, `SIZE(x)`, and columns, `n+1`;
    !! both are 0 for invalid input
  END SUBROUTINE JacobiEvalAll2_
END INTERFACE JacobiEvalAll_

!----------------------------------------------------------------------------
!                                                                 JacobiEval1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one Jacobi polynomial at one point.
!
! Returns the standard Jacobi polynomial of degree `n` at `x`. The weight
! is `(1-x)^alpha (1+x)^beta`.
!
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is zero.
! The function does not report an error.
!
! Returns:
!   ans : REAL(DFP) - polynomial value
!
! Formula:
!   $$ans=P_n^{(\alpha,\beta)}(x)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEval_test_1.F90)
!
! See also: [[JacobiEval2]]

INTERFACE JacobiEval
  MODULE PURE FUNCTION JacobiEval1(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! polynomial value
  END FUNCTION JacobiEval1
END INTERFACE JacobiEval

!----------------------------------------------------------------------------
!                                                                 JacobiEval2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one Jacobi polynomial at many points.
!
! Returns the standard Jacobi polynomial of degree `n` at each point of
! `x`. The weight is `(1-x)^alpha (1+x)^beta`.
!
! If `alpha <= -1`, `beta <= -1` or `n < 0`, every entry of the result
! is zero. The function does not report an error.
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ans_i=P_n^{(\alpha,\beta)}(x_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEval_test_1.F90)
!
! See also: [[JacobiEval1]]

INTERFACE JacobiEval
  MODULE PURE FUNCTION JacobiEval2(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! polynomial values, `ans(i)` is the value at `x(i)`
  END FUNCTION JacobiEval2
END INTERFACE JacobiEval

!----------------------------------------------------------------------------
!                                                             JacobiEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a Jacobi polynomial expansion at one point.
!
! Evaluates the sum of the Jacobi polynomials of degree 0 to `n` at `x`.
! Each polynomial has its own coefficient in `coeff`.
!
! @warning
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - expansion value
!
! Formula:
!   $$ans=\sum_{j=0}^{n}c_j P_j^{(\alpha,\beta)}(x)$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiEvalSum_test_2.F90)
!   with one point, `alpha /= beta` and `n = 0`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiEvalSum_test_3.F90)
!   with invalid input, the result is 0
!
! See also: [[JacobiEvalSum2]]

INTERFACE JacobiEvalSum
  MODULE PURE FUNCTION JacobiEvalSum1(n, alpha, beta, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients `c_j`, indexed from 0 to `n`
    REAL(DFP) :: ans
    !! expansion value
  END FUNCTION JacobiEvalSum1
END INTERFACE JacobiEvalSum

!----------------------------------------------------------------------------
!                                                             JacobiEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a Jacobi polynomial expansion at many points.
!
! Evaluates the sum of the Jacobi polynomials of degree 0 to `n` at every
! point of `x`. Each polynomial has its own coefficient in `coeff`.
!
! @warning
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ans_i=\sum_{j=0}^{n}c_j P_j^{(\alpha,\beta)}(x_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiEvalSum_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiEvalSum_test_2.F90)
!   with `alpha /= beta` and `n = 0`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiEvalSum_test_3.F90)
!   with invalid input, the result is 0
!
! See also: [[JacobiEvalSum1]]

INTERFACE JacobiEvalSum
  MODULE PURE FUNCTION JacobiEvalSum2(n, alpha, beta, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients `c_j`, indexed from 0 to `n`
    REAL(DFP) :: ans(SIZE(x))
    !! expansion values, `ans(i)` is the value at `x(i)`
  END FUNCTION JacobiEvalSum2
END INTERFACE JacobiEvalSum

!----------------------------------------------------------------------------
!                                                         JacobiGradientEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of one Jacobi polynomial at
!   one point.
!
! Returns the first derivative of the Jacobi polynomial of degree `n` at
! `x`. If `n < 1`, the result is zero.
!
! The function uses the derivative identity in the formula below. It
! works for every `alpha > -1` and `beta > -1`, also for
! `alpha + beta = -1`.
!
! @warning
! If `alpha <= -1` or `beta <= -1`, the result is 0.
! @endwarning
!
! Changes:
!   2026-12-08: use the derivative identity; this fixes NaN for
!   `alpha + beta = -1`. The result is zero for `n < 0`.
!   2026-12-08: the result is zero for `alpha <= -1` or `beta <= -1`.
!
! Returns:
!   ans : REAL(DFP) - derivative value
!
! Formula:
!   $$ans=\frac{d}{dx}P_n^{(\alpha,\beta)}(x)
!   =\frac{n+\alpha+\beta+1}{2}P_{n-1}^{(\alpha+1,\beta+1)}(x)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGradientEval_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEval_test_2.F90)
!   with `alpha /= beta`, `n = 0` and `n = 1`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEval_test_3.F90)
!   with `alpha + beta = -1`
!
! See also: [[JacobiGradientEval2]]

INTERFACE JacobiGradientEval
  MODULE PURE FUNCTION JacobiGradientEval1(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! derivative value
  END FUNCTION JacobiGradientEval1
END INTERFACE JacobiGradientEval

!----------------------------------------------------------------------------
!                                                        JacobiGradientEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of one Jacobi polynomial at
!   many points.
!
! Returns the first derivative of the Jacobi polynomial of degree `n` at
! each point of `x`. If `n < 1`, the result is zero.
!
! The function uses the derivative identity in the formula below. It
! works for every `alpha > -1` and `beta > -1`, also for
! `alpha + beta = -1`.
!
! @warning
! If `alpha <= -1` or `beta <= -1`, every result is 0.
! @endwarning
!
! Changes:
!   2026-12-08: use the derivative identity; this fixes NaN for
!   `alpha + beta = -1`. The result is zero for `n < 0`.
!   2026-12-08: the result is zero for `alpha <= -1` or `beta <= -1`.
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ans_i=\frac{d}{dx}P_n^{(\alpha,\beta)}(x_i)
!   =\frac{n+\alpha+\beta+1}{2}P_{n-1}^{(\alpha+1,\beta+1)}(x_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGradientEval_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEval_test_2.F90)
!   with `alpha /= beta`, `n = 0` and `n = 1`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEval_test_3.F90)
!   with `alpha + beta = -1`
!
! See also: [[JacobiGradientEval1]]

INTERFACE JacobiGradientEval
  MODULE PURE FUNCTION JacobiGradientEval2(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! derivative values, `ans(i)` is the value at `x(i)`
  END FUNCTION JacobiGradientEval2
END INTERFACE JacobiGradientEval

!----------------------------------------------------------------------------
!                                                      JacobiGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Returns a vector. Entry `j+1` holds the first derivative of the
! polynomial of degree `j`. Entry 1 is zero.
!
! @warning
! The function does not check `alpha` and `beta`. If `alpha <= -1` or
! `beta <= -1`, the result has no meaning.
! @endwarning
!
! If `n < 0`, the result is empty.
!
! Changes:
!   2026-12-08: use the derivative identity; this fixes NaN for
!   `alpha + beta = -1`.
!
! Returns:
!   ans : REAL(DFP) - vector of size `n+1`
!
! Formula:
!   $$ans_{j+1}=\frac{d}{dx}P_j^{(\alpha,\beta)}(x)
!   =\frac{j+\alpha+\beta+1}{2}P_{j-1}^{(\alpha+1,\beta+1)}(x),
!   \quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll_test_2.F90)
!   with one point
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll_test_3.F90)
!   with `alpha + beta = -1`
!
! See also: [[JacobiGradientEvalAll1_]], [[JacobiGradientEvalAll2]]

INTERFACE JacobiGradientEvalAll
  MODULE PURE FUNCTION JacobiGradientEvalAll1(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(n + 1)
    !! derivative values, `ans(j+1)` is degree `j`
  END FUNCTION JacobiGradientEvalAll1
END INTERFACE JacobiGradientEvalAll

!----------------------------------------------------------------------------
!                                                     JacobiGradientEvalAll1_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n at one point.
!
! Fills a preallocated vector with the first derivatives of the Jacobi
! polynomials of degree 0 to `n` at `x`. Entry `j+1` of `ans` holds the
! derivative of the polynomial of degree `j`. Entry 1 is zero.
!
! If `n < 0`, the routine sets `tsize` to 0 and leaves `ans` unchanged.
!
! @warning
! The routine does not check `alpha` and `beta`. If `alpha <= -1` or
! `beta <= -1`, the result has no meaning.
! @endwarning
!
! @note
! `ans` must have at least `n+1` entries. The routine does not check this.
! @endnote
!
! Changes:
!   2026-12-08: use the derivative identity; this fixes NaN for
!   `alpha + beta = -1`.
!
! Formula:
!   $$ans_{j+1}=\frac{d}{dx}P_j^{(\alpha,\beta)}(x)
!   =\frac{j+\alpha+\beta+1}{2}P_{j-1}^{(\alpha+1,\beta+1)}(x),
!   \quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll__test_2.F90)
!   with one point, larger storage and `n = -1`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll__test_3.F90)
!   with `alpha + beta = -1`
!
! See also: [[JacobiGradientEvalAll1]]

INTERFACE JacobiGradientEvalAll_
  MODULE PURE SUBROUTINE JacobiGradientEvalAll1_(n, alpha, beta, x, &
                                                 ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! derivative values; the active range is `1:n+1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written, `n+1`, or 0 if `n < 0`
  END SUBROUTINE JacobiGradientEvalAll1_
END INTERFACE JacobiGradientEvalAll_

!----------------------------------------------------------------------------
!                                                     JacobiGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Returns a matrix with one row per point and one column per degree.
! Column `j+1` holds the first derivative of the polynomial of degree
! `j`. The column for degree 0 is zero.
!
! @warning
! The function does not check `alpha` and `beta`. If `alpha <= -1` or
! `beta <= -1`, the result has no meaning.
! @endwarning
!
! If `n < 0`, the result has no columns.
!
! Changes:
!   2026-12-08: use the derivative identity; this fixes NaN for
!   `alpha + beta = -1`.
!
! Returns:
!   ans : REAL(DFP) - matrix of size `SIZE(x)` by `n+1`
!
! Formula:
!   $$ans_{i,j+1}=\frac{d}{dx}P_j^{(\alpha,\beta)}(x_i)
!   =\frac{j+\alpha+\beta+1}{2}P_{j-1}^{(\alpha+1,\beta+1)}(x_i),
!   \quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll_test_2.F90)
!   with `alpha /= beta` and `alpha = beta = -0.5`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll_test_3.F90)
!   with `alpha + beta = -1`
!
! See also: [[JacobiGradientEvalAll1]], [[JacobiGradientEvalAll1_]]

INTERFACE JacobiGradientEvalAll
  MODULE PURE FUNCTION JacobiGradientEvalAll2(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! derivative values, `ans(i, j+1)` is degree `j` at `x(i)`
  END FUNCTION JacobiGradientEvalAll2
END INTERFACE JacobiGradientEvalAll

!----------------------------------------------------------------------------
!                                                     JacobiGradientEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n at many points.
!
! Fills a preallocated matrix with the first derivatives of the Jacobi
! polynomials of degree 0 to `n` at every point of `x`. Row `i` belongs to
! `x(i)`. Column `j+1` belongs to degree `j`. Column 1 is zero.
!
! If `n < 0`, the routine sets `nrow` and `ncol` to 0 and leaves `ans`
! unchanged.
!
! @warning
! The routine does not check `alpha` and `beta`. If `alpha <= -1` or
! `beta <= -1`, the result has no meaning.
! @endwarning
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n+1` columns. The routine
! does not check this.
! @endnote
!
! Changes:
!   2026-12-08: use the derivative identity; this fixes NaN for
!   `alpha + beta = -1`.
!
! Formula:
!   $$ans_{i,j+1}=\frac{d}{dx}P_j^{(\alpha,\beta)}(x_i)
!   =\frac{j+\alpha+\beta+1}{2}P_{j-1}^{(\alpha+1,\beta+1)}(x_i),
!   \quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll__test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll__test_2.F90)
!   with larger storage and `alpha /= beta`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalAll__test_3.F90)
!   with `alpha + beta = -1`
!
! See also: [[JacobiGradientEvalAll2]], [[JacobiGradientEvalAll1_]]

INTERFACE JacobiGradientEvalAll_
  MODULE PURE SUBROUTINE JacobiGradientEvalAll2_(n, alpha, beta, x, &
                                                 ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! derivative values; the active range is `1:nrow, 1:ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `SIZE(x)`.
    !! `ncol` is the number of columns written, `n+1`.
    !! Both are 0 if `n < 0`.
  END SUBROUTINE JacobiGradientEvalAll2_
END INTERFACE JacobiGradientEvalAll_

!----------------------------------------------------------------------------
!                                                      JacobiGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of a Jacobi expansion at one point.
!
! Evaluates the first derivative of a Jacobi expansion at `x`. The
! expansion is the sum of the Jacobi polynomials of degree 0 to `n`, each
! multiplied by its coefficient in `coeff`.
!
! @warning
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - derivative value
!
! Formula:
!   $$ans=\sum_{j=0}^{n}c_j\frac{d}{dx}P_j^{(\alpha,\beta)}(x)$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_2.F90)
!   with one point, `alpha /= beta` and `n = 2`
!
! See also: [[JacobiGradientEvalSum2]], [[JacobiGradientEvalSum3]]

INTERFACE JacobiGradientEvalSum
  MODULE PURE FUNCTION JacobiGradientEvalSum1(n, alpha, beta, x, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients `c_j`, indexed from 0 to `n`
    REAL(DFP) :: ans
    !! value of the first derivative of the expansion at `x`
  END FUNCTION JacobiGradientEvalSum1
END INTERFACE JacobiGradientEvalSum

!----------------------------------------------------------------------------
!                                                     JacobiGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of a Jacobi expansion at many points.
!
! Evaluates the first derivative of a Jacobi expansion at every point of
! `x`. The expansion is the sum of the Jacobi polynomials of degree 0 to
! `n`, each multiplied by its coefficient in `coeff`.
!
! @warning
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ans_i=\sum_{j=0}^{n}c_j\frac{d}{dx}P_j^{(\alpha,\beta)}(x_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_2.F90)
!   with `alpha /= beta` and `n = 2`
!
! See also: [[JacobiGradientEvalSum1]], [[JacobiGradientEvalSum4]]

INTERFACE JacobiGradientEvalSum
  MODULE PURE FUNCTION JacobiGradientEvalSum2(n, alpha, beta, x, coeff) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients `c_j`, indexed from 0 to `n`
    REAL(DFP) :: ans(SIZE(x))
    !! derivative values, `ans(i)` is the value at `x(i)`
  END FUNCTION JacobiGradientEvalSum2
END INTERFACE JacobiGradientEvalSum

!----------------------------------------------------------------------------
!                                                      JacobiGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the kth derivative of a Jacobi expansion at one point.
!
! Evaluates the `k`th derivative of a Jacobi expansion at `x`. The
! expansion is the sum of the Jacobi polynomials of degree 0 to `n`, each
! multiplied by its coefficient in `coeff`.
!
! If `k > n` or `k < 0`, the result is zero. If `k = 0`, the result is
! the value of the expansion, from [[JacobiEvalSum]].
!
! @warning
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - derivative value
!
! Formula:
!   $$ans=\sum_{j=0}^{n}c_j\frac{d^k}{dx^k}P_j^{(\alpha,\beta)}(x)$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_2.F90)
!   with one point, `k = 1`, `k = 2` and `k > n`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_3.F90)
!   with `k = 0` and `k < 0`
!
! See also: [[JacobiGradientEvalSum1]], [[JacobiGradientEvalSum4]]

INTERFACE JacobiGradientEvalSum
  MODULE PURE FUNCTION JacobiGradientEvalSum3(n, alpha, beta, x, coeff, k) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients `c_j`, indexed from 0 to `n`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative; `k = 0` gives the sum itself
    REAL(DFP) :: ans
    !! value of the `k`th derivative of the expansion at `x`
  END FUNCTION JacobiGradientEvalSum3
END INTERFACE JacobiGradientEvalSum

!----------------------------------------------------------------------------
!                                                     JacobiGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the kth derivative of a Jacobi expansion at many points.
!
! Evaluates the `k`th derivative of a Jacobi expansion at every point of
! `x`. The expansion is the sum of the Jacobi polynomials of degree 0 to
! `n`, each multiplied by its coefficient in `coeff`.
!
! If `k > n` or `k < 0`, every result is zero. If `k = 0`, the result
! is the value of the expansion, from [[JacobiEvalSum]].
!
! @warning
! If `alpha <= -1`, `beta <= -1` or `n < 0`, the result is 0.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ans_i=\sum_{j=0}^{n}c_j\frac{d^k}{dx^k}P_j^{(\alpha,\beta)}(x_i)$$
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_2.F90)
!   with `k = 1`, `k = 2` and `k > n`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientEvalSum_test_3.F90)
!   with `k = 0` and `k < 0`
!
! See also: [[JacobiGradientEvalSum2]], [[JacobiGradientEvalSum3]]

INTERFACE JacobiGradientEvalSum
  MODULE PURE FUNCTION JacobiGradientEvalSum4(n, alpha, beta, x, coeff, k) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! coefficients `c_j`, indexed from 0 to `n`
    INTEGER(I4B), INTENT(IN) :: k
    !! order of the derivative; `k = 0` gives the sum itself
    REAL(DFP) :: ans(SIZE(x))
    !! derivative values, `ans(i)` is the value at `x(i)`
  END FUNCTION JacobiGradientEvalSum4
END INTERFACE JacobiGradientEvalSum

!----------------------------------------------------------------------------
!                                                           JacobiTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from values at quadrature points.
!
! Returns the modal coefficients of a function. The array `coeff` holds
! the function values at the `n+1` quadrature points `x`. The array `w`
! holds the weights of the points.
!
! Coefficient `j` is a weighted sum of `coeff` times the Jacobi polynomial
! of degree `j`. The function then divides the sum by the weighted squared
! norm of that polynomial.
!
! @note
! `x`, `w` and `quadType` must describe the same quadrature rule, built
! for the same `alpha` and `beta`. The function does not check this.
! @endnote
!
! @note
! If `quadType` is `GaussLobatto`, the coefficient of degree `n` uses a
! corrected norm.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - modal coefficients, indexed from 0 to `n`
!
! Formula:
!   $$c_j=\frac{1}{\gamma_j}\sum_{k=0}^{n}w_k f_k P_j^{(\alpha,\beta)}(x_k)$$
!   Here $f_k$ is `coeff(k)` and $\gamma_j$ is the weighted squared norm of
!   $P_j^{(\alpha,\beta)}$.
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiTransform_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiTransform_test_2.F90)
!   with `alpha = 1` and `beta = 0`
!
! See also: [[JacobiTransform1_]], [[JacobiTransform4_]],
! [[JacobiNormSQR]]

INTERFACE JacobiTransform
  MODULE PURE FUNCTION JacobiTransform1(n, alpha, beta, coeff, x, w, &
                                        quadType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! values of the function at the quadrature points `x`
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` belongs to degree `j`
  END FUNCTION JacobiTransform1
END INTERFACE JacobiTransform

!----------------------------------------------------------------------------
!                                                         JacobiTransform_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from values at quadrature points.
!
! Fills a preallocated vector with the modal coefficients of a function.
! The array `coeff` holds the function values at the quadrature points
! `x`. The array `w` holds the weights of the points. The number of points
! can be larger than `n+1`.
!
! Coefficient `j` is a weighted sum of `coeff` times the Jacobi polynomial
! of degree `j`. The routine then divides the sum by the weighted squared
! norm of that polynomial.
!
! The routine sets `tsize` to `n+1`. It leaves the entries of `ans` after
! `tsize` unchanged.
!
! @note
! `x`, `w` and `quadType` must describe the same quadrature rule, built
! for the same `alpha` and `beta`. The routine does not check this.
! @endnote
!
! @note
! `ans` must have at least `n+1` entries. The routine does not check this.
! @endnote
!
! @note
! If `quadType` is `GaussLobatto` and there are `n+1` points, the
! coefficient of degree `n` uses a corrected norm.
! @endnote
!
! Formula:
!   $$c_j=\frac{1}{\gamma_j}\sum_{k=0}^{m-1}w_k f_k P_j(x_k)$$
!   Here $m$ is the number of points, $f_k$ is `coeff(k)` and $\gamma_j$ is
!   the weighted squared norm of $P_j^{(\alpha,\beta)}$.
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiTransform__test_1.F90)
!
! See also: [[JacobiTransform1]], [[JacobiTransform4_]],
! [[JacobiNormSQR]]

INTERFACE JacobiTransform_
  MODULE PURE SUBROUTINE JacobiTransform1_(n, alpha, beta, coeff, x, w, &
                                           quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! values of the function at the quadrature points `x`,
    !! one entry per point
    REAL(DFP), INTENT(IN) :: x(0:)
    !! quadrature points, same size as `coeff`
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, same size as `coeff`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients; the active range is `0:n`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n+1`
  END SUBROUTINE JacobiTransform1_
END INTERFACE JacobiTransform_

!----------------------------------------------------------------------------
!                                                           JacobiTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from precomputed polynomial values.
!
! Fills a preallocated vector with the modal coefficients of a function.
! The array `coeff` holds the function values at the quadrature points.
! The matrix `PP` holds the Jacobi polynomials of degree 0 to `n` at those
! points. The array `w` holds the weights of the points.
!
! Coefficient `j` is a weighted sum of `coeff` times column `j` of `PP`.
! The routine then divides the sum by the weighted squared norm of the
! polynomial of degree `j`.
!
! The routine sets `tsize` to `n+1`. It leaves the entries of `ans` after
! `tsize` unchanged.
!
! @note
! `PP`, `w` and `quadType` must describe the same quadrature rule, built
! for the same `alpha` and `beta`. The routine does not check this.
! @endnote
!
! @note
! `ans` must have at least `n+1` entries. The routine does not check this.
! @endnote
!
! @note
! If `quadType` is `GaussLobatto` and there are `n+1` points, the
! coefficient of degree `n` uses a corrected norm.
! @endnote
!
! Formula:
!   $$c_j=\frac{1}{\gamma_j}\sum_{k=0}^{m-1}w_k f_k PP_{k,j}$$
!   Here $m$ is the number of points, $f_k$ is `coeff(k)` and $\gamma_j$ is
!   the weighted squared norm of $P_j^{(\alpha,\beta)}$.
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiTransform__test_2.F90)
!   with `PP`, `Gauss` and `GaussLobatto` points
!
! See also: [[JacobiTransform1_]], [[JacobiNormSQR]]

INTERFACE JacobiTransform_
  MODULE PURE SUBROUTINE JacobiTransform4_(n, alpha, beta, coeff, PP, w, &
                                           quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! values of the function at the quadrature points,
    !! one entry per point
    REAL(DFP), INTENT(IN) :: PP(0:, 0:)
    !! Jacobi polynomials at the quadrature points.
    !! Row `k` is point `k`. Column `j` is degree `j`.
    !! It has one row per point and at least `n+1` columns.
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, same size as `coeff`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients; the active range is `0:n`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n+1`
  END SUBROUTINE JacobiTransform4_
END INTERFACE JacobiTransform_

!----------------------------------------------------------------------------
!                                                           JacobiTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients of a function on an interval.
!
! Returns the modal coefficients of the function `f` on the interval
! `[x1, x2]`.
!
! The function does the following steps.
!
! 1. It builds `n+1` quadrature points of type `quadType` on `[-1, 1]`.
! 2. It maps the points linearly to `[x1, x2]` and calls `f` there.
! 3. It computes the coefficients from these values, as
!    [[JacobiTransform1]] does.
!
! The polynomials live on `[-1, 1]`. The coefficients therefore describe
! `f` after the map of `[x1, x2]` onto `[-1, 1]`.
!
! @note
! `f` must point to a function before the call.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - modal coefficients, indexed from 0 to `n`
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiTransform_test_2.F90)
!   with `f` on `[0, 2]`, `Gauss` and `GaussLobatto` points
!
! See also: [[JacobiTransform3_]], [[JacobiTransform1]]

INTERFACE JacobiTransform
  MODULE FUNCTION JacobiTransform3(n, alpha, beta, f, quadType, x1, x2) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one real variable, defined on `[x1, x2]`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left end `x1` and right end `x2` of the interval of `f`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` belongs to degree `j`
  END FUNCTION JacobiTransform3
END INTERFACE JacobiTransform

!----------------------------------------------------------------------------
!                                                         JacobiTransform_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients of a function on an interval.
!
! Fills a preallocated vector with the modal coefficients of the function
! `f` on the interval `[x1, x2]`.
!
! The routine does the following steps.
!
! 1. It builds `n+1` quadrature points of type `quadType` on `[-1, 1]`.
! 2. It maps the points linearly to `[x1, x2]` and calls `f` there.
! 3. It computes the coefficients from these values, as
!    [[JacobiTransform1_]] does.
!
! The polynomials live on `[-1, 1]`. The coefficients therefore describe
! `f` after the map of `[x1, x2]` onto `[-1, 1]`.
!
! The routine sets `tsize` to `n+1`. It leaves the entries of `ans` after
! `tsize` unchanged.
!
! @note
! `f` must point to a function before the call.
! @endnote
!
! @note
! `ans` must have at least `n+1` entries. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiTransform__test_2.F90)
!   with `f` on `[0, 2]`
!
! See also: [[JacobiTransform3]], [[JacobiTransform1_]]

INTERFACE JacobiTransform_
  MODULE SUBROUTINE JacobiTransform3_(n, alpha, beta, f, quadType, x1, x2, &
                                      ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! exponent of `(1-x)` in the weight, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! exponent of `(1+x)` in the weight, `beta > -1`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one real variable, defined on `[x1, x2]`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left end `x1` and right end `x2` of the interval of `f`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients; the active range is `0:n`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n+1`
  END SUBROUTINE JacobiTransform3_
END INTERFACE JacobiTransform_

!----------------------------------------------------------------------------
!                                                        JacobiInvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a polynomial expansion.
!
! Evaluates the Jacobi expansion with modal coefficients `coeff` at the
! point `x`.
! The coefficient `coeff(j)` multiplies the Jacobi polynomial of
! degree `j`.
!
! If `alpha` or `beta` is not greater than -1, `ans` is not set.
!
! Returns:
!   ans : REAL(DFP) - value of the expansion at `x`
!
! Formula:
!   $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiInvTransform_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiInvTransform_test_2.F90)
!
! See also: [[JacobiTransform]], [[JacobiEvalSum]]

INTERFACE JacobiInvTransform
  MODULE PURE FUNCTION JacobiInvTransform1(n, alpha, beta, coeff, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the expansion, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, indexed from 0 to `n`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! value of the expansion at `x`
  END FUNCTION JacobiInvTransform1
END INTERFACE JacobiInvTransform

!----------------------------------------------------------------------------
!                                                        JacobiInvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a polynomial expansion.
!
! Evaluates the Jacobi expansion with modal coefficients `coeff` at
! every point of `x`.
! The coefficient `coeff(j)` multiplies the Jacobi polynomial of
! degree `j`.
!
! If `alpha` or `beta` is not greater than -1, `ans` is not set.
!
! Returns:
!   ans : REAL(DFP) - values of the expansion, `SIZE(ans) = SIZE(x)`
!
! Formula:
!   $$y(x_i)=\sum_{j=0}^{n}c_j p_j(x_i)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiInvTransform_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiInvTransform_test_2.F90)
!
! See also: [[JacobiTransform]], [[JacobiEvalSum]]

INTERFACE JacobiInvTransform
  MODULE PURE FUNCTION JacobiInvTransform2(n, alpha, beta, coeff, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the expansion, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, indexed from 0 to `n`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! values of the expansion at the points `x`
  END FUNCTION JacobiInvTransform2
END INTERFACE JacobiInvTransform

!----------------------------------------------------------------------------
!                                                      JacobiGradientCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Differentiate modal coefficients in the same family.
!
! Takes the modal coefficients of a Jacobi expansion and returns the
! modal coefficients of its first derivative.
! Both expansions use the same Jacobi polynomials up to degree `n`.
!
! The derivative has degree `n - 1`, so the last entry `ans(n)` is
! always zero.
! If `n` is 0, the result is zero.
! The function also works for `alpha + beta = -1`.
!
! Changes:
!   2026-12-08: use the simplified coefficient for degree 0; this fixes
!   NaN for `alpha + beta = -1`.
!
! Returns:
!   ans : REAL(DFP) - derivative coefficients, indexed from 0 to `n`
!
! Formula:
!   $$\sum_{j=0}^{n}d_j p_j(x)=\sum_{j=0}^{n}c_j p_j'(x)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiGradientCoeff_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiGradientCoeff_test_2.F90)
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiGradientCoeff_test_3.F90)
!   with `alpha + beta = -1` and `n = 3`
!
! See also: [[JacobiTransform]], [[JacobiInvTransform]]

INTERFACE JacobiGradientCoeff
  MODULE PURE FUNCTION JacobiGradientCoeff1(n, alpha, beta, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
      !! highest degree of the expansion, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
      !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
      !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
      !! modal coefficients `c_j`, for example from `JacobiTransform`
    REAL(DFP) :: ans(0:n)
      !! modal coefficients `d_j` of the derivative, with `ans(n) = 0`
  END FUNCTION JacobiGradientCoeff1
END INTERFACE JacobiGradientCoeff

!----------------------------------------------------------------------------
!                                                              JacobiDMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the nodal first derivative matrix.
!
! Returns the matrix that differentiates a nodal polynomial.
! The matrix acts on the values of a polynomial at the `n + 1` nodes `x`.
! The product gives the first derivative at the same nodes.
!
! The nodes must be the points of a Jacobi quadrature rule, in the order
! that [[JacobiQuadrature]] returns them.
! The rule is `Gauss` or `GaussLobatto`, and `quadType` must name it.
! For any other `quadType`, the routine returns a zero matrix. The
! function is `PURE`, so it prints no error.
!
! Changes:
! - 2026-12-09: an unsupported `quadType` gives a zero matrix. Before,
!   `ans` was left undefined.
!
! Returns:
!   ans : REAL(DFP) - differentiation matrix `D`, indexed from 0 to `n`
!   in both directions
!
! Formula:
!   $$f'(x_i)=\sum_{j=0}^{n}D_{ij} f(x_j)$$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiDMatrix_test_1.F90)
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiDMatrix_test_2.F90)
!   with `GaussLobatto` and `Gauss` nodes, and `alpha` not equal to `beta`
! - [test 3](|base|JacobiPolynomialUtility/examples/JacobiDMatrix_test_3.F90)
!   `Gauss` points with `alpha` not equal to `beta`
! - [test 4](|base|JacobiPolynomialUtility/examples/JacobiDMatrix_test_4.F90)
!   unsupported `quadType`
!
! See also: [[JacobiQuadrature]]

INTERFACE JacobiDMatrix
  MODULE PURE FUNCTION JacobiDMatrix1(n, alpha, beta, x, quadType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
      !! interpolation degree, `n >= 0`; there are `n + 1` nodes
    REAL(DFP), INTENT(IN) :: alpha
      !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
      !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(0:n)
      !! quadrature nodes
    INTEGER(I4B), INTENT(IN) :: quadType
      !! quadrature type, `Gauss` or `GaussLobatto` from `GlobalData`
    REAL(DFP) :: ans(0:n, 0:n)
      !! differentiation matrix
  END FUNCTION JacobiDMatrix1
END INTERFACE JacobiDMatrix

!----------------------------------------------------------------------------
!                                                         JacobiLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the degree `n` Jacobi polynomial at one
!   point.
!
! Returns the second derivative of the Jacobi polynomial of degree `n`
! at the point `x`.
! For `n < 2`, the result is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivative at `x`
!
! Formula:
!   $$ \frac{d^2}{dx^2} P_n^{(\alpha,\beta)} =
!   \frac{(n+\alpha+\beta+1)(n+\alpha+\beta+2)}{4}
!   P_{n-2}^{(\alpha+2,\beta+2)} $$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEval_test_1.F90)
!   estimates the second derivative with `JacobiGradientEval`
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEval_test_2.F90)
!   calls this routine and expects the exact second derivative
!
! See also: [[JacobiGradientEval]]

INTERFACE JacobiLaplacianEval
  MODULE PURE FUNCTION JacobiLaplacianEval1(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the Jacobi polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! second derivative of the polynomial of degree `n` at `x`
  END FUNCTION JacobiLaplacianEval1
END INTERFACE JacobiLaplacianEval

!----------------------------------------------------------------------------
!                                                        JacobiLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the degree `n` Jacobi polynomial at many
!   points.
!
! Returns the second derivative of the Jacobi polynomial of degree `n`
! at every point of `x`.
! For `n < 2`, the result is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, `SIZE(ans) = SIZE(x)`
!
! Formula:
!   $$ \frac{d^2}{dx^2} P_n^{(\alpha,\beta)} =
!   \frac{(n+\alpha+\beta+1)(n+\alpha+\beta+2)}{4}
!   P_{n-2}^{(\alpha+2,\beta+2)} $$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEval_test_1.F90)
!   estimates the second derivative with `JacobiGradientEval`
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEval_test_2.F90)
!   calls this routine and expects the exact second derivative
!
! See also: [[JacobiGradientEval]]

INTERFACE JacobiLaplacianEval
  MODULE PURE FUNCTION JacobiLaplacianEval2(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the Jacobi polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! second derivatives of the polynomial of degree `n` at `x`
  END FUNCTION JacobiLaplacianEval2
END INTERFACE JacobiLaplacianEval

!----------------------------------------------------------------------------
!                                                      JacobiLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Jacobi polynomials of degree 0 to `n` at
!   one point.
!
! Returns the second derivatives of all Jacobi polynomials of degree
! 0 to `n` at the point `x`.
! Entry `ans(j + 1)` belongs to the polynomial of degree `j`.
! The entries of degree 0 and 1 are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, `SIZE(ans) = n + 1`
!
! Formula:
!   $$ans_{j+1}=p_j''(x), \quad j=0,\ldots,n$$
!   $$ p_j'' = \frac{(j+\alpha+\beta+1)(j+\alpha+\beta+2)}{4}
!   P_{j-2}^{(\alpha+2,\beta+2)} $$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll_test_1.F90)
!   estimates the second derivative with `JacobiGradientEval`
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll_test_2.F90)
!   calls this routine and expects the exact second derivatives
!
! See also: [[JacobiLaplacianEval]], [[JacobiLaplacianEvalAll_]]

INTERFACE JacobiLaplacianEvalAll
  MODULE PURE FUNCTION JacobiLaplacianEvalAll1(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(n + 1)
    !! second derivatives of the polynomials of degree 0 to `n` at `x`
  END FUNCTION JacobiLaplacianEvalAll1
END INTERFACE JacobiLaplacianEvalAll

!----------------------------------------------------------------------------
!                                                    JacobiLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Jacobi polynomials of degree 0 to `n` at
!   one point, into a given vector.
!
! Fills the preallocated vector `ans`.
! It writes the second derivatives of all Jacobi polynomials of degree
! 0 to `n` at the point `x`.
! Entry `ans(j + 1)` belongs to the polynomial of degree `j`.
! The entries of degree 0 and 1 are zero.
! The rest of `ans` is not changed.
! If `n < 0`, `tsize` is 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ans_{j+1}=p_j''(x), \quad j=0,\ldots,n$$
!   $$ p_j'' = \frac{(j+\alpha+\beta+1)(j+\alpha+\beta+2)}{4}
!   P_{j-2}^{(\alpha+2,\beta+2)} $$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll__test_1.F90)
!   estimates the second derivative with `JacobiGradientEval`
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll__test_2.F90)
!   calls this routine and expects the exact second derivatives
!
! See also: [[JacobiLaplacianEvalAll]]

INTERFACE JacobiLaplacianEvalAll_
  MODULE PURE SUBROUTINE JacobiLaplacianEvalAll1_(n, alpha, beta, x, &
                                                  ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! second derivatives of the polynomials of degree 0 to `n` at `x`.
    !! `SIZE(ans)` must be at least `n + 1`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`, `n + 1`
  END SUBROUTINE JacobiLaplacianEvalAll1_
END INTERFACE JacobiLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                     JacobiLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Jacobi polynomials of degree 0 to `n` at
!   many points.
!
! Returns the second derivatives of all Jacobi polynomials of degree
! 0 to `n` at every point of `x`.
! Entry `ans(i, j + 1)` belongs to the point `x(i)` and the polynomial of
! degree `j`.
! The columns of degree 0 and 1 are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, shape `(SIZE(x), n + 1)`
!
! Formula:
!   $$ans_{i,j+1}=p_j''(x_i), \quad j=0,\ldots,n$$
!   $$ p_j'' = \frac{(j+\alpha+\beta+1)(j+\alpha+\beta+2)}{4}
!   P_{j-2}^{(\alpha+2,\beta+2)} $$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll_test_1.F90)
!   estimates the second derivative with `JacobiGradientEval`
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll_test_2.F90)
!   calls this routine and expects the exact second derivatives
!
! See also: [[JacobiLaplacianEval]], [[JacobiLaplacianEvalAll_]]

INTERFACE JacobiLaplacianEvalAll
  MODULE PURE FUNCTION JacobiLaplacianEvalAll2(n, alpha, beta, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! second derivatives, one row per point and one column per degree
  END FUNCTION JacobiLaplacianEvalAll2
END INTERFACE JacobiLaplacianEvalAll

!----------------------------------------------------------------------------
!                                                    JacobiLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Jacobi polynomials of degree 0 to `n` at
!   many points, into a given matrix.
!
! Fills the preallocated matrix `ans`.
! It writes the second derivatives of all Jacobi polynomials of degree
! 0 to `n` at every point of `x`.
! Entry `ans(i, j + 1)` belongs to the point `x(i)` and the polynomial of
! degree `j`.
! The columns of degree 0 and 1 are zero.
! The rest of `ans` is not changed.
! If `n < 0`, `nrow` and `ncol` are 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ans_{i,j+1}=p_j''(x_i), \quad j=0,\ldots,n$$
!   $$ p_j'' = \frac{(j+\alpha+\beta+1)(j+\alpha+\beta+2)}{4}
!   P_{j-2}^{(\alpha+2,\beta+2)} $$
!
! Examples
!
! - [test 1](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll__test_1.F90)
!   estimates the second derivative with `JacobiGradientEval`
! - [test 2](|base|JacobiPolynomialUtility/examples/JacobiLaplacianEvalAll__test_2.F90)
!   calls this routine and expects the exact second derivatives
!
! See also: [[JacobiLaplacianEvalAll]]

INTERFACE JacobiLaplacianEvalAll_
  MODULE PURE SUBROUTINE JacobiLaplacianEvalAll2_(n, alpha, beta, x, &
                                                  ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: alpha
    !! first Jacobi parameter, `alpha > -1`
    REAL(DFP), INTENT(IN) :: beta
    !! second Jacobi parameter, `beta > -1`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! second derivatives, one row per point and one column per degree.
    !! `ans` needs at least `SIZE(x)` rows and `n + 1` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`,
    !! `SIZE(x)` and `n + 1`
  END SUBROUTINE JacobiLaplacianEvalAll2_
END INTERFACE JacobiLaplacianEvalAll_

END MODULE JacobiPolynomialUtility

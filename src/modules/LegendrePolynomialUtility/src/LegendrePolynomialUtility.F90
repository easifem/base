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
! summary: Legendre evaluation, recurrence, quadrature and transforms.
!
! This module collects the tools for Legendre polynomials on the interval
! `[-1, 1]` with weight `1`. It covers the recurrence coefficients, norms,
! evaluation, gradients, quadrature rules and transforms.
!
! The standard Legendre polynomial `P_n` satisfies `P_n(1) = 1`.
! The degree `n` of a polynomial is not the same as the number of
! quadrature points. Check the argument description of each routine.
!
! The docs write `qp` for `TypeQuadratureOpt` of `BaseType`. For example,
! `qp%Gauss` selects the Gauss rule.

MODULE LegendrePolynomialUtility
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: LegendreAlpha
PUBLIC :: LegendreBeta
PUBLIC :: GetLegendreRecurrenceCoeff
PUBLIC :: GetLegendreRecurrenceCoeff2
PUBLIC :: LegendreLeadingCoeff
PUBLIC :: LegendreLeadingCoeffRatio
PUBLIC :: LegendreNormSQR
PUBLIC :: LegendreNormSQR2
PUBLIC :: LegendreNormSqrRatio
PUBLIC :: LegendreJacobiMatrix
PUBLIC :: LegendreGaussQuadrature
PUBLIC :: LegendreJacobiRadauMatrix
PUBLIC :: LegendreGaussRadauQuadrature
PUBLIC :: LegendreJacobiLobattoMatrix
PUBLIC :: LegendreGaussLobattoQuadrature
PUBLIC :: LegendreZeros
PUBLIC :: LegendreQuadrature
PUBLIC :: LegendreEval
PUBLIC :: LegendreEvalAll
PUBLIC :: LegendreEvalAll_
PUBLIC :: LegendreMonomialExpansionAll
PUBLIC :: LegendreMonomialExpansion
PUBLIC :: LegendreGradientEvalAll
PUBLIC :: LegendreGradientEvalAll_
PUBLIC :: LegendreGradientEval
PUBLIC :: LegendreLaplacianEvalAll
PUBLIC :: LegendreLaplacianEvalAll_
PUBLIC :: LegendreLaplacianEval
PUBLIC :: LegendreEvalSum
PUBLIC :: LegendreGradientEvalSum
PUBLIC :: LegendreTransform
PUBLIC :: LegendreTransform_
PUBLIC :: LegendreInvTransform
PUBLIC :: LegendreGradientCoeff
PUBLIC :: LegendreDMatrix
PUBLIC :: LegendreDMatEvenOdd

!----------------------------------------------------------------------------
!                                                             LegendreAlpha
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficient alpha of the monic Legendre recurrence.
!
! Returns $\alpha_n$ in the recurrence of the monic Legendre polynomials
! $\pi_j$. A monic polynomial has leading coefficient one.
!
! $$ \pi_{n+1} = (x - \alpha_n) \pi_n - \beta_n \pi_{n-1} $$
!
! The result is always zero, because the Legendre polynomials are
! symmetric about `x = 0`.
!
! Returns:
!   ans : REAL(DFP) - the coefficient $\alpha_n$, which is `0`
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreAlpha_test_1.F90)
!
! See also: [[LegendreBeta]], [[GetLegendreRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION LegendreAlpha(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, use `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient $\alpha_n$, always zero
  END FUNCTION LegendreAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                              LegendreBeta
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficient beta of the monic Legendre recurrence.
!
! Returns $\beta_n$ in the recurrence of the monic Legendre polynomials
! $\pi_j$. A monic polynomial has leading coefficient one.
!
! $$ \pi_{n+1} = (x - \alpha_n) \pi_n - \beta_n \pi_{n-1} $$
!
! For `n = 0`, the value is the integral of the weight over `[-1, 1]`,
! which is `2`.
!
! Returns:
!   ans : REAL(DFP) - the coefficient $\beta_n$
!
! Formula:
!   $$ \beta_0 = 2, \quad \beta_n = \frac{n^2}{4n^2-1} \;\; (n \ge 1) $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreBeta_test_1.F90)
!
! See also: [[LegendreAlpha]], [[GetLegendreRecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION LegendreBeta(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! index of the coefficient, use `n >= 0`
    REAL(DFP) :: ans
    !! the coefficient $\beta_n$
  END FUNCTION LegendreBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetLegendreRecurrenceCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficients of the monic Legendre recurrence.
!
! Computes `n` coefficients of the three term recurrence of the monic
! Legendre polynomials $\pi_j$. A monic polynomial has leading
! coefficient one. The recurrence is
!
! $$ \pi_{j+1} = (x - \alpha_j) \pi_j - \beta_j \pi_{j-1} $$
!
! The arrays start at index `0`. The value `betaCoeff(0)` is the integral
! of the weight over `[-1, 1]`, which is `2`.
!
! If `n < 1`, the routine returns and leaves the arrays unchanged.
!
! Formula:
!   $$ \alpha_j = 0, \quad \beta_0 = 2, \quad
!   \beta_j = \frac{j^2}{4j^2-1} \;\; (j \ge 1) $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/GetLegendreRecurrenceCoeff_test_1.F90)
!
! See also: [[GetLegendreRecurrenceCoeff2]], [[LegendreAlpha]],
! [[LegendreBeta]]

INTERFACE
  MODULE PURE SUBROUTINE GetLegendreRecurrenceCoeff(n, alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, use `n >= 1`
    REAL(DFP), INTENT(OUT) :: alphaCoeff(0:n - 1)
    !! coefficients $\alpha_j$, size is `n`, all zero
    REAL(DFP), INTENT(OUT) :: betaCoeff(0:n - 1)
    !! coefficients $\beta_j$, size is `n`
  END SUBROUTINE GetLegendreRecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetLegendreRecurrenceCoeff2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficients of the standard Legendre recurrence.
!
! Computes `n` coefficients of the three term recurrence of the standard
! Legendre polynomials $P_j$. The recurrence is
!
! $$ P_{j+1} = (A_j x + B_j) P_j - C_j P_{j-1} $$
!
! The arrays start at index `0`. The caller must set `P_0 = 1` and
! `P_1 = x` before using the recurrence.
!
! If `n < 1`, the routine returns and leaves the arrays unchanged.
!
! Formula:
!   $$ A_j = \frac{2j+1}{j+1}, \quad B_j = 0, \quad C_j = \frac{j}{j+1} $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/GetLegendreRecurrenceCoeff2_test_1.F90)
!
! See also: [[GetLegendreRecurrenceCoeff]]

INTERFACE
  MODULE PURE SUBROUTINE GetLegendreRecurrenceCoeff2(n, A, B, C)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, use `n >= 1`
    REAL(DFP), INTENT(OUT) :: A(0:n - 1)
    !! multiplier of `x`, size is `n`
    REAL(DFP), INTENT(OUT) :: B(0:n - 1)
    !! constant term, size is `n`, always zero
    REAL(DFP), INTENT(OUT) :: C(0:n - 1)
    !! multiplier of the previous polynomial, size is `n`
  END SUBROUTINE GetLegendreRecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                         LegendreLeadingCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the leading coefficient of a Legendre polynomial.
!
! Returns the coefficient of $x^n$ in the standard Legendre polynomial
! of degree `n`.
! The routine computes it as a product of real numbers, so it does not
! overflow for large `n`.
!
! Changes:
! - 2026-12-09: computed as $\prod_{k=1}^{n}(2k-1)/k$. Before, the
!   integer factorials overflowed and the result was wrong for `n >= 7`.
!
! Returns:
!   ans : REAL(DFP) - the leading coefficient $k_n$
!
! Formula:
!   $$ k_n = \frac{(2n)!}{2^n (n!)^2} = \prod_{k=1}^{n}\frac{2k-1}{k} $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLeadingCoeff_test_1.F90)
!
! See also: [[LegendreLeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION LegendreLeadingCoeff(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! coefficient of $x^n$ in the degree `n` polynomial
  END FUNCTION LegendreLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                                 LegendreLeadingCoeffRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of two consecutive leading coefficients.
!
! Returns the leading coefficient of the standard Legendre polynomial of
! degree `n+1` divided by the one of degree `n`.
!
! Returns:
!   ans : REAL(DFP) - the ratio $k_{n+1}/k_n$
!
! Formula:
!   $$ \frac{k_{n+1}}{k_n} = \frac{2n+1}{n+1} $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLeadingCoeffRatio_test_1.F90)
!
! See also: [[LegendreLeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION LegendreLeadingCoeffRatio(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! ratio of the leading coefficients of degree `n+1` and `n`
  END FUNCTION LegendreLeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                            LegendreNormSQR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the squared norm of the Legendre polynomial of degree n.
!
! Returns the integral of the square of the standard Legendre polynomial
! of degree `n` over `[-1, 1]`. The weight is `1`.
!
! Returns:
!   ans : REAL(DFP) - the squared norm $h_n$
!
! Formula:
!   $$ h_n = \int_{-1}^{1} P_n(x)^2 \, dx = \frac{2}{2n+1} $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreNormSQR_test_1.F90)
!
! See also: [[LegendreNormSQR2]], [[LegendreNormSQRRatio]]

INTERFACE
  MODULE PURE FUNCTION LegendreNormSQR(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! squared norm of the degree `n` polynomial
  END FUNCTION LegendreNormSQR
END INTERFACE

!----------------------------------------------------------------------------
!                                                            LegendreNormSQR2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the squared norms of degrees zero through n.
!
! Returns an array with the squared norm of every standard Legendre
! polynomial from degree `0` to degree `n`. The weight is `1` on the
! interval `[-1, 1]`.
!
! Returns:
!   ans : REAL(DFP) - array indexed from `0` to `n`
!
! Formula:
!   $$ h_j = \frac{2}{2j+1}, \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreNormSQR2_test_1.F90)
!
! See also: [[LegendreNormSQR]]

INTERFACE
  MODULE PURE FUNCTION LegendreNormSQR2(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP) :: ans(0:n)
    !! squared norms, `ans(j)` is the value for degree `j`
  END FUNCTION LegendreNormSQR2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      LegendreNormSQRRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of two consecutive squared norms.
!
! Returns the ratio of the squared norm of degree `n+1` to the squared
! norm of degree `n`. The norm is the standard Legendre norm, with
! weight `1` on the interval `[-1, 1]`.
!
! Returns:
!   ans : REAL(DFP) - the ratio $h_{n+1}/h_n$
!
! Formula:
!   $$ \frac{h_{n+1}}{h_n} = \frac{2n+1}{2n+3} $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreNormSqrRatio_test_1.F90)
!
! See also: [[LegendreNormSQR]]

INTERFACE
  MODULE PURE FUNCTION LegendreNormSQRRatio(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! ratio of the squared norms of degree `n+1` and `n`
  END FUNCTION LegendreNormSQRRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                      LegendreJacobiMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Jacobi matrix of the Legendre
! polynomials.
!
! Returns the diagonal `D` and the off diagonal `E` of the matrix.
! The matrix has `n` rows.
! Its eigenvalues are the zeros of the Legendre polynomial of degree `n`.
!
! If `alphaCoeff` or `betaCoeff` is present, the routine also returns the
! recurrence coefficients of the monic Legendre polynomials.
! These arrays start at index zero.
!
! If `n < 1`, the routine returns without writing anything.
!
! Formula:
!   $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreJacobiMatrix_test_1.F90)
!
! See also: [[LegendreJacobiRadauMatrix]], [[LegendreJacobiLobattoMatrix]]

INTERFACE
  MODULE PURE SUBROUTINE LegendreJacobiMatrix(n, D, E, alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix, `n >= 1`
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n - 1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! recurrence coefficient `alpha` of the monic Legendre polynomials,
    !! indices 0 to `n - 1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! recurrence coefficient `beta` of the monic Legendre polynomials,
    !! indices 0 to `n - 1`
  END SUBROUTINE LegendreJacobiMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LegendreGaussQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the `n` Gauss-Legendre points and weights.
!
! Returns `n` points in `pt`, in increasing order.
! They are the zeros of the Legendre polynomial of degree `n`.
! If `wt` is present, it returns the matching weights.
!
! The rule integrates polynomials up to degree `2n - 1` exactly on
! the interval from -1 to 1.
!
! @note
! The routine needs the LAPACK95 package.
! Without it, the routine only prints an error message.
! @endnote
!
! Formula:
!   $$\int_{-1}^{1} f(x)\,dx\simeq\sum_{i=1}^{n} w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGaussQuadrature_test_1.F90)
!
! See also: [[LegendreQuadrature]], [[LegendreJacobiMatrix]]

INTERFACE
  MODULE SUBROUTINE LegendreGaussQuadrature(n, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points, which is also the degree of the polynomial
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature points, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n`
  END SUBROUTINE LegendreGaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                               LegendreJacobiRadauMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Jacobi matrix of the
! Gauss-Radau rule.
!
! Returns the diagonal `D` and the off diagonal `E` of the matrix.
! The matrix has `n + 1` rows.
! Its eigenvalues are the points of the Gauss-Radau rule.
! The rule includes the end point `a`.
!
! The first `n` rows come from [[LegendreJacobiMatrix]].
! The routine then replaces the last diagonal and off diagonal entries.
! This adds the end point `a` to the rule.
!
! If `alphaCoeff` or `betaCoeff` is present, the routine also returns the
! recurrence coefficients of the monic Legendre polynomials.
! These arrays start at index zero.
!
! If `n = 0`, the matrix has one row and `D(1) = a`.
! This gives the one point rule at the end point `a`.
! The routine then writes nothing else.
!
! If `n < 0`, the routine returns without writing anything.
!
! Changes:
!   2026-12-08: `n = 0` gives `D(1) = a`; before, `D` was not set.
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreJacobiRadauMatrix_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreJacobiRadauMatrix_test_2.F90)
!   with `n = 0`
!
! See also: [[LegendreGaussRadauQuadrature]], [[LegendreJacobiMatrix]]

INTERFACE
  MODULE PURE SUBROUTINE LegendreJacobiRadauMatrix(a, n, D, E, alphaCoeff, &
    & betaCoeff)
    REAL(DFP), INTENT(IN) :: a
    !! end point of the interval that the rule includes, -1 or +1
    INTEGER(I4B), INTENT(IN) :: n
    !! one less than the number of rows, `n >= 0`
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n + 1`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! recurrence coefficient `alpha` of the monic Legendre polynomials,
    !! indices 0 to `n - 1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! recurrence coefficient `beta` of the monic Legendre polynomials,
    !! indices 0 to `n - 1`
  END SUBROUTINE LegendreJacobiRadauMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                LegendreGaussRadauQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the `n + 1` Gauss-Radau-Legendre points and weights.
!
! Returns `n + 1` points in `pt`, in increasing order.
! One of the points is the end point `a`.
! If `wt` is present, it returns the matching weights.
!
! The rule integrates polynomials up to degree `2n` exactly on
! the interval from -1 to 1.
!
! If `n = 0`, the rule has one point, the end point `a`, with weight 2.
!
! @note
! The routine needs the LAPACK95 package.
! Without it, the routine only prints an error message.
! @endnote
!
! Formula:
!   $$\int_{-1}^{1} f(x)\,dx\simeq\sum_{i=1}^{n+1} w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGaussRadauQuadrature_test_1.F90)
!
! See also: [[LegendreQuadrature]], [[LegendreJacobiRadauMatrix]]

INTERFACE
  MODULE SUBROUTINE LegendreGaussRadauQuadrature(a, n, pt, wt)
    REAL(DFP), INTENT(IN) :: a
    !! end point of the interval that the rule includes, -1 or +1
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the Legendre polynomial, one less than the number of points
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature points, size `n + 1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n + 1`
  END SUBROUTINE LegendreGaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                               LegendreJacobiLobattoMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Jacobi matrix of the
! Gauss-Lobatto rule.
!
! Returns the diagonal `D` and the off diagonal `E` of the matrix.
! The matrix has `n + 2` rows.
! Its eigenvalues are the points of the Gauss-Lobatto rule.
! The rule includes both end points, -1 and +1.
!
! The first `n + 1` rows come from [[LegendreJacobiMatrix]].
! The routine then replaces the last diagonal and off diagonal entries.
! This adds the end points to the rule.
!
! If `alphaCoeff` or `betaCoeff` is present, the routine also returns the
! recurrence coefficients of the monic Legendre polynomials.
! These arrays start at index zero.
!
! If `n < 0`, the routine returns without writing anything.
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreJacobiLobattoMatrix_test_1.F90)
!
! See also: [[LegendreGaussLobattoQuadrature]], [[LegendreJacobiMatrix]]

INTERFACE
  MODULE PURE SUBROUTINE LegendreJacobiLobattoMatrix(n, D, E, alphaCoeff, &
    & betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! two less than the number of rows, `n >= 0`
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n + 2`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n + 1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! recurrence coefficient `alpha` of the monic Legendre polynomials,
    !! indices 0 to `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! recurrence coefficient `beta` of the monic Legendre polynomials,
    !! indices 0 to `n`
  END SUBROUTINE LegendreJacobiLobattoMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                              LegendreGaussLobattoQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the `n + 2` Gauss-Lobatto-Legendre points and weights.
!
! Returns `n + 2` points in `pt`, in increasing order.
! The first point is -1 and the last point is +1.
! If `wt` is present, it returns the matching weights.
!
! The rule integrates polynomials up to degree `2n + 1` exactly on
! the interval from -1 to 1.
!
! @note
! The routine needs the LAPACK95 package.
! Without it, the routine only prints an error message.
! @endnote
!
! @warning
! A Lobatto rule needs at least two points, so `n >= 0`.
! If `n < 0`, the routine prints an error and sets `pt` and `wt` to 0.
! @endwarning
!
! Formula:
!   $$\int_{-1}^{1} f(x)\,dx\simeq\sum_{i=1}^{n+2} w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGaussLobattoQuadrature_test_1.F90)
!
! See also: [[LegendreQuadrature]], [[LegendreJacobiLobattoMatrix]]

INTERFACE
  MODULE SUBROUTINE LegendreGaussLobattoQuadrature(n, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the Legendre polynomial, two less than the number of points
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature points, size `n + 2`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n + 2`
  END SUBROUTINE LegendreGaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                              LegendreZeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the zeros of the Legendre polynomial of degree `n`.
!
! The polynomial has `n` zeros, all inside the interval from -1 to 1.
! Do not rely on the order of the zeros.
!
! Returns:
!   ans : REAL(DFP) - the `n` zeros
!
! Formula:
!   $$P_n(z_i)=0,\quad 1\le i\le n$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreZeros_test_1.F90)
!
! See also: [[LegendreGaussQuadrature]]

INTERFACE
  MODULE FUNCTION LegendreZeros(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the Legendre polynomial, `n >= 1`
    REAL(DFP) :: ans(n)
    !! zeros of the polynomial
  END FUNCTION LegendreZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                          LegendreQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute `n` Legendre quadrature points and weights of a chosen
! rule.
!
! Returns `n` points in `pt`.
! If `wt` is present, it returns the matching weights.
! The argument `quadType` selects the rule.
!
! - `Gauss`: the Gauss-Legendre rule.
! - `GaussRadau` or `GaussRadauLeft`: the Gauss-Radau rule that includes
!   the end point -1.
! - `GaussRadauRight`: the Gauss-Radau rule that includes the end point +1.
! - `GaussLobatto`: the Gauss-Lobatto rule, which includes both end points.
!
! The constants are components of `TypeQuadratureOpt` in `BaseType`.
! The `GaussLegendre` names select the same rules: `GaussLegendre`,
! `GaussLegendreRadau`, `GaussLegendreRadauLeft`,
! `GaussLegendreRadauRight` and `GaussLegendreLobatto`.
! For any other `quadType`, the routine prints an error with `ErrorMsg`
! and sets `pt` and `wt` to zero.
!
! If `onlyInside` is true, the routine drops the end points of the
! Radau and Lobatto rules.
! It builds a rule with one more point for Radau, or two more for Lobatto.
! Then it removes the end points and keeps `n` interior points.
! The `Gauss` rule has no end points, so `onlyInside` has no effect on it.
! The default is false.
!
! @note
! The routine needs the LAPACK95 package.
! @endnote
!
! Changes:
! - 2026-12-09: accepts the `GaussLegendre` names. An unsupported
!   `quadType` gives an error and zero output. Before, `pt` and `wt`
!   were left undefined.
!
! Formula:
!   $$\int_{-1}^{1} f(x)\,dx\simeq\sum_{i=1}^{n} w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreQuadrature_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreQuadrature_test_2.F90)
!   all rules and `onlyInside`
! - [test 3](|base|LegendrePolynomialUtility/examples/LegendreQuadrature_test_3.F90)
!   one point Radau rules, and `n = 1` for Lobatto (an error)
! - [test 5](|base|LegendrePolynomialUtility/examples/LegendreQuadrature_test_5.F90)
!   `onlyInside` without `wt`
! - [test 4](|base|LegendrePolynomialUtility/examples/LegendreQuadrature_test_4.F90)
!   `GaussLegendre` names and an unsupported `quadType`
!
! See also: [[LegendreGaussQuadrature]], [[LegendreGaussRadauQuadrature]],
! [[LegendreGaussLobattoQuadrature]]

INTERFACE
  MODULE SUBROUTINE LegendreQuadrature(n, pt, wt, quadType, onlyInside)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of points to return, `n >= 1`
    !! the polynomial degree is `n` for `Gauss`, `n - 1` for the Radau
    !! rules and `n - 2` for `GaussLobatto`
    REAL(DFP), INTENT(OUT) :: pt(n)
    !! quadrature points
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! rule to use: `Gauss`, `GaussRadau`, `GaussRadauLeft`,
    !! `GaussRadauRight` or `GaussLobatto`, or their `GaussLegendre` names
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyInside
    !! if true, the points exclude the end points; default false
  END SUBROUTINE LegendreQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                             LegendreEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the Legendre polynomial of degree `n` at one point.
!
! Returns the value of the polynomial at the point `x`.
! If `n < 0`, it returns 0.
! The routine does not check that `x` lies in the interval from -1 to 1.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$ans=P_n(x)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEval_test_1.F90)
!
! See also: [[LegendreEvalAll]]

INTERFACE
  MODULE PURE FUNCTION LegendreEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, usually between -1 and 1
    REAL(DFP) :: ans
    !! value of the polynomial of degree `n` at `x`
  END FUNCTION LegendreEval1
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the Legendre polynomial of degree `n`.
!
! This generic name joins the specific routines that evaluate one
! polynomial.
! This block lists the version for a single point, [[LegendreEval1]].
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEval_test_1.F90)
!
! See also: [[LegendreEval1]]

INTERFACE LegendreEval
  MODULE PROCEDURE LegendreEval1
END INTERFACE LegendreEval

!----------------------------------------------------------------------------
!                                                          LegendreEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the Legendre polynomial of degree `n` at many points.
!
! Returns the value of the polynomial at each entry of `x`.
! If `n < 0`, it returns zeros.
! The routine does not check that `x` lies in the interval from -1 to 1.
!
! Returns:
!   ans : REAL(DFP) - values at the points, size `SIZE(x)`
!
! Formula:
!   $$ans_i=P_n(x_i)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEval_test_1.F90)
!
! See also: [[LegendreEval1]]

INTERFACE
  MODULE PURE FUNCTION LegendreEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation, usually between -1 and 1
    REAL(DFP) :: ans(SIZE(x))
    !! values of the polynomial of degree `n` at the points `x`
  END FUNCTION LegendreEval2
END INTERFACE

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the Legendre polynomial of degree `n`.
!
! This generic name joins the specific routines that evaluate one
! polynomial.
! This block lists the version for many points, [[LegendreEval2]].
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEval_test_1.F90)
!
! See also: [[LegendreEval2]]

INTERFACE LegendreEval
  MODULE PROCEDURE LegendreEval2
END INTERFACE LegendreEval

!----------------------------------------------------------------------------
!                                                            LegendreEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Returns the Legendre polynomials of degree 0 to `n` at one point `x`.
! Entry `ans(j + 1)` holds the polynomial of degree `j`.
!
! If `n < 0`, the result is empty.
!
! Returns:
!   ans : REAL(DFP) - values of degrees 0 to `n`, size `n + 1`
!
! Formula:
!   $$ans_{j+1}=P_j(x), \quad 0 \le j \le n$$
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreEvalAll_test_2.F90)
!
! See also: [[LegendreEvalAll1_]], [[LegendreEvalAll2]]

INTERFACE LegendreEvalAll
  MODULE PURE FUNCTION LegendreEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    !! the routine computes the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, usually between -1 and 1
    REAL(DFP) :: ans(n + 1)
    !! values of the polynomials of degree 0 to `n` at `x`
  END FUNCTION LegendreEvalAll1
END INTERFACE LegendreEvalAll

!----------------------------------------------------------------------------
!                                                         LegendreEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Writes the Legendre polynomials of degree 0 to `n` at one point `x`
! into `ans`.
! Entry `ans(j + 1)` holds the polynomial of degree `j`.
! The routine never allocates.
!
! If `n < 0`, it sets `tsize` to 0 and leaves `ans` unchanged.
!
! @note
! `ans` must hold at least `n + 1` entries.
! The routine does not check this.
! Entries after `tsize` are not changed.
! @endnote
!
! Formula:
!   $$ans_{j+1}=P_j(x), \quad 0 \le j \le n$$
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreEvalAll__test_2.F90)
!
! See also: [[LegendreEvalAll1]], [[LegendreEvalAll2_]]

INTERFACE LegendreEvalAll_
  MODULE PURE SUBROUTINE LegendreEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    !! the routine computes the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, usually between -1 and 1
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values of the polynomials of degree 0 to `n` at `x`
    !! active entries are `ans(1:n + 1)`, so `SIZE(ans) >= n + 1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of active entries in `ans`, equal to `n + 1`
  END SUBROUTINE LegendreEvalAll1_
END INTERFACE LegendreEvalAll_

!----------------------------------------------------------------------------
!                                                           LegendreEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Returns the Legendre polynomials of degree 0 to `n` at many points.
! Row `i` belongs to the point `x(i)`.
! Column `j + 1` belongs to the polynomial of degree `j`.
!
! If `n < 0`, the result is empty.
!
! Returns:
!   ans : REAL(DFP) - values, shape `(SIZE(x), n + 1)`
!
! Formula:
!   $$ans_{i,j+1}=P_j(x_i), \quad 0 \le j \le n$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEvalAll_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreEvalAll_test_2.F90)
!
! See also: [[LegendreEvalAll2_]], [[LegendreEvalAll1]]

INTERFACE LegendreEvalAll
  MODULE PURE FUNCTION LegendreEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    !! the routine computes the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation, usually between -1 and 1
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! `ans(i, j + 1)` is the polynomial of degree `j` at `x(i)`
  END FUNCTION LegendreEvalAll2
END INTERFACE LegendreEvalAll

!----------------------------------------------------------------------------
!                                                          LegendreEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Writes the Legendre polynomials of degree 0 to `n` at many points
! into `ans`.
! Row `i` belongs to the point `x(i)`.
! Column `j + 1` belongs to the polynomial of degree `j`.
! The routine never allocates.
!
! If `n < 0`, it sets `nrow` and `ncol` to 0 and leaves `ans` unchanged.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! The routine does not check this.
! Entries outside the active block are not changed.
! @endnote
!
! Formula:
!   $$ans_{i,j+1}=P_j(x_i), \quad 0 \le j \le n$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEvalAll__test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreEvalAll__test_2.F90)
!
! See also: [[LegendreEvalAll2]], [[LegendreEvalAll1_]]

INTERFACE LegendreEvalAll_
  MODULE PURE SUBROUTINE LegendreEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    !! the routine computes the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation, usually between -1 and 1
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! `ans(i, j + 1)` is the polynomial of degree `j` at `x(i)`
    !! active block is `ans(1:SIZE(x), 1:n + 1)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of active rows in `ans`, equal to `SIZE(x)`
    !! `ncol` is the number of active columns, equal to `n + 1`
  END SUBROUTINE LegendreEvalAll2_
END INTERFACE LegendreEvalAll_

!----------------------------------------------------------------------------
!                                             LegendreMonomialExpansionAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Expand all polynomials through degree n in monomials.
!
! Returns the monomial coefficients of the Legendre polynomials of
! degree 0 to `n`.
! Column `j + 1` holds the coefficients of the polynomial of degree `j`.
! Row `k + 1` holds the coefficient of `x**k`.
! Entries above the degree of a polynomial are zero.
!
! If `n < 0`, the result is empty.
!
! Returns:
!   ans : REAL(DFP) - coefficients, shape `(n + 1, n + 1)`
!
! Formula:
!   $$P_j(x)=\sum_{k=0}^{j} ans_{k+1,j+1} x^k$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreMonomialExpansionAll_test_1.F90)
!
! See also: [[LegendreMonomialExpansion]]

INTERFACE
  MODULE PURE FUNCTION LegendreMonomialExpansionAll(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    REAL(DFP) :: ans(1:n + 1, 1:n + 1)
    !! `ans(k + 1, j + 1)` is the coefficient of `x**k` in `P_j`
  END FUNCTION LegendreMonomialExpansionAll
END INTERFACE

!----------------------------------------------------------------------------
!                                             LegendreMonomialExpansion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Expand one polynomial in monomials.
!
! Returns the monomial coefficients of the Legendre polynomial of
! degree `n`.
! Entry `k + 1` holds the coefficient of `x**k`.
!
! Returns:
!   ans : REAL(DFP) - coefficients, size `n + 1`
!
! Formula:
!   $$P_n(x)=\sum_{k=0}^{n} ans_{k+1} x^k$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreMonomialExpansion_test_1.F90)
!
! See also: [[LegendreMonomialExpansionAll]]

INTERFACE
  MODULE PURE FUNCTION LegendreMonomialExpansion(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans(1:n + 1)
    !! `ans(k + 1)` is the coefficient of `x**k`
  END FUNCTION LegendreMonomialExpansion
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Returns the first derivatives of the Legendre polynomials of degree
! 0 to `n` at one point `x`.
! Entry `ans(j + 1)` holds the derivative of the polynomial of degree `j`.
!
! If `n < 0`, the result is empty.
!
! Returns:
!   ans : REAL(DFP) - derivatives of degrees 0 to `n`, size `n + 1`
!
! Formula:
!   $$ans_{j+1}=P_j'(x), \quad 0 \le j \le n$$
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalAll_test_2.F90)
!
! See also: [[LegendreGradientEvalAll1_]], [[LegendreGradientEvalAll2]]

INTERFACE LegendreGradientEvalAll
  MODULE PURE FUNCTION LegendreGradientEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    !! the routine computes the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, usually between -1 and 1
    REAL(DFP) :: ans(1:n + 1)
    !! first derivatives of the polynomials of degree 0 to `n` at `x`
  END FUNCTION LegendreGradientEvalAll1
END INTERFACE LegendreGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Writes the first derivatives of the Legendre polynomials of degree
! 0 to `n` at one point `x` into `ans`.
! Entry `ans(j + 1)` holds the derivative of the polynomial of degree `j`.
! The routine never allocates.
!
! If `n < 0`, it sets `tsize` to 0 and leaves `ans` unchanged.
!
! @note
! `ans` must hold at least `n + 1` entries.
! The routine does not check this.
! Entries after `tsize` are not changed.
! @endnote
!
! Formula:
!   $$ans_{j+1}=P_j'(x), \quad 0 \le j \le n$$
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalAll__test_2.F90)
!
! See also: [[LegendreGradientEvalAll1]]

INTERFACE LegendreGradientEvalAll_
  MODULE PURE SUBROUTINE LegendreGradientEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree of the polynomials, `n >= 0`
    !! the routine computes the degrees 0 to `n`
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation, usually between -1 and 1
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! first derivatives of the polynomials of degree 0 to `n` at `x`
    !! active entries are `ans(1:n + 1)`, so `SIZE(ans) >= n + 1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of active entries in `ans`, equal to `n + 1`
  END SUBROUTINE LegendreGradientEvalAll1_
END INTERFACE LegendreGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Returns the first derivatives of the Legendre polynomials of degree
! 0 to `n` at every point in `x`.
! Row `i` belongs to the point `x(i)`.
! Column `j + 1` belongs to the polynomial of degree `j`.
!
! If `n < 0`, the result is empty.
!
! Returns:
!   ans : REAL(DFP) - matrix of size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$ ans_{i,j+1} = p_j'(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalAll_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalAll_test_2.F90)
!   compares rows with single-point calls
!
! See also: [[LegendreGradientEvalAll2_]]

INTERFACE LegendreGradientEvalAll
  MODULE PURE FUNCTION LegendreGradientEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! first derivatives, `ans(i, j + 1)` is the derivative of degree
    !! `j` at `x(i)`
  END FUNCTION LegendreGradientEvalAll2
END INTERFACE LegendreGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Writes the first derivatives of the Legendre polynomials of degree
! 0 to `n` at every point in `x` into `ans`.
! Row `i` belongs to the point `x(i)`.
! Column `j + 1` belongs to the polynomial of degree `j`.
!
! `ans` may be larger than needed.
! The routine fills only the first `nrow` rows and `ncol` columns.
! It does not touch the other entries.
!
! If `n` is negative, it sets `nrow` and `ncol` to 0 and leaves `ans`
! unchanged.
!
! Formula:
!   $$ ans_{i,j+1} = p_j'(x_i), \quad 0 \le j \le n $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalAll__test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalAll__test_2.F90)
!   with larger buffers
!
! See also: [[LegendreGradientEvalAll2]]

INTERFACE LegendreGradientEvalAll_
  MODULE PURE SUBROUTINE LegendreGradientEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! first derivatives, needs at least `SIZE(x)` rows and `n + 1`
    !! columns; `ans(i, j + 1)` is the derivative of degree `j` at `x(i)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `SIZE(x)`
    !! `ncol` is the number of columns written, `n + 1`
  END SUBROUTINE LegendreGradientEvalAll2_
END INTERFACE LegendreGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative.
!
! Returns the first derivative of the Legendre polynomial of degree `n`
! at the point `x`.
!
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - derivative of the degree `n` polynomial at `x`
!
! Formula:
!   $$ ans = p_n'(x) $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGradientEval_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEval_test_2.F90)
!   negative `n`
!
! See also: [[LegendreGradientEval2]]

INTERFACE LegendreGradientEval
  MODULE PURE FUNCTION LegendreGradientEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! derivative of the degree `n` polynomial at `x`
  END FUNCTION LegendreGradientEval1
END INTERFACE LegendreGradientEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative.
!
! Returns the first derivative of the Legendre polynomial of degree `n`
! at every point in `x`.
!
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ ans_i = p_n'(x_i) $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGradientEval_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEval_test_2.F90)
!   negative `n`
!
! See also: [[LegendreGradientEval1]]

INTERFACE LegendreGradientEval
  MODULE PURE FUNCTION LegendreGradientEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! derivative of the degree `n` polynomial at each `x(i)`
  END FUNCTION LegendreGradientEval2
END INTERFACE LegendreGradientEval

!----------------------------------------------------------------------------
!                                                     LegendreEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a polynomial expansion.
!
! Returns the value of a Legendre series at the point `x`.
! The series is the sum of the Legendre polynomials of degree 0 to `n`,
! each multiplied by its coefficient in `coeff`.
!
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - value of the series at `x`
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} c_j p_j(x) $$
!
! where `c_j` is `coeff(j)`.
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEvalSum_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreEvalSum_test_2.F90)
!   at one point
!
! See also: [[LegendreEvalSum2]]

INTERFACE LegendreEvalSum
  MODULE PURE FUNCTION LegendreEvalSum1(n, x, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j`
    !! polynomial
    REAL(DFP) :: ans
    !! value of the series at `x`
  END FUNCTION LegendreEvalSum1
END INTERFACE LegendreEvalSum

!----------------------------------------------------------------------------
!                                                          LegendreEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a polynomial expansion.
!
! Returns the value of a Legendre series at every point in `x`.
! The series is the sum of the Legendre polynomials of degree 0 to `n`,
! each multiplied by its coefficient in `coeff`.
!
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} c_j p_j(x_i) $$
!
! where `c_j` is `coeff(j)`.
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreEvalSum_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreEvalSum_test_2.F90)
!   with several points
!
! See also: [[LegendreEvalSum1]]

INTERFACE LegendreEvalSum
  MODULE PURE FUNCTION LegendreEvalSum2(n, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j`
    !! polynomial
    REAL(DFP) :: ans(SIZE(x))
    !! value of the series at each `x(i)`
  END FUNCTION LegendreEvalSum2
END INTERFACE LegendreEvalSum

!----------------------------------------------------------------------------
!                                             LegendreGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the derivative of a polynomial expansion.
!
! Returns the first derivative of a Legendre series at the point `x`.
! The series is the sum of the Legendre polynomials of degree 0 to `n`,
! each multiplied by its coefficient in `coeff`.
!
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - derivative of the series at `x`
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} c_j p_j'(x) $$
!
! where `c_j` is `coeff(j)`.
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalSum_test_2.F90)
!   at one point
!
! See also: [[LegendreGradientEvalSum2]], [[LegendreGradientEvalSum3]]

INTERFACE LegendreGradientEvalSum
  MODULE PURE FUNCTION LegendreGradientEvalSum1(n, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j`
    !! polynomial
    REAL(DFP) :: ans
    !! derivative of the series at `x`
  END FUNCTION LegendreGradientEvalSum1
END INTERFACE LegendreGradientEvalSum

!----------------------------------------------------------------------------
!                                              LegendreGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the derivative of a polynomial expansion.
!
! Returns the first derivative of a Legendre series at every point in `x`.
! The series is the sum of the Legendre polynomials of degree 0 to `n`,
! each multiplied by its coefficient in `coeff`.
!
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} c_j p_j'(x_i) $$
!
! where `c_j` is `coeff(j)`.
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalSum_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalSum_test_2.F90)
!
! See also: [[LegendreGradientEvalSum1]], [[LegendreGradientEvalSum4]]

INTERFACE LegendreGradientEvalSum
  MODULE PURE FUNCTION LegendreGradientEvalSum2(n, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j`
    !! polynomial
    REAL(DFP) :: ans(SIZE(x))
    !! derivative of the series at each `x(i)`
  END FUNCTION LegendreGradientEvalSum2
END INTERFACE LegendreGradientEvalSum

!----------------------------------------------------------------------------
!                                              LegendreGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the derivative of a polynomial expansion.
!
! Returns the `k`th derivative of a Legendre series at the point `x`.
! The series is the sum of the Legendre polynomials of degree 0 to `n`,
! each multiplied by its coefficient in `coeff`.
!
! With `k = 0` it returns the series itself.
! If `k` is larger than `n`, it returns 0.
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - `k`th derivative of the series at `x`
!
! Formula:
!   $$ ans = \sum_{j=0}^{n} c_j p_j^{(k)}(x) $$
!
! where `c_j` is `coeff(j)`.
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalSum_test_2.F90)
!
! See also: [[LegendreGradientEvalSum1]], [[LegendreGradientEvalSum4]]

INTERFACE LegendreGradientEvalSum
  MODULE PURE FUNCTION LegendreGradientEvalSum3(n, x, coeff, k) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j`
    !! polynomial
    INTEGER(I4B), INTENT(IN) :: k
    !! derivative order, `k >= 0`
    REAL(DFP) :: ans
    !! `k`th derivative of the series at `x`
  END FUNCTION LegendreGradientEvalSum3
END INTERFACE LegendreGradientEvalSum

!----------------------------------------------------------------------------
!                                             LegendreGradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the derivative of a polynomial expansion.
!
! Returns the `k`th derivative of a Legendre series at every point in `x`.
! The series is the sum of the Legendre polynomials of degree 0 to `n`,
! each multiplied by its coefficient in `coeff`.
!
! With `k = 0` it returns the series itself.
! If `k` is larger than `n`, it returns zeros.
! If `n` is negative, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - vector of size `SIZE(x)`
!
! Formula:
!   $$ ans_i = \sum_{j=0}^{n} c_j p_j^{(k)}(x_i) $$
!
! where `c_j` is `coeff(j)`.
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreGradientEvalSum_test_2.F90)
!
! See also: [[LegendreGradientEvalSum2]], [[LegendreGradientEvalSum3]]

INTERFACE LegendreGradientEvalSum
  MODULE PURE FUNCTION LegendreGradientEvalSum4(n, x, coeff, k) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! series coefficients, `coeff(j)` multiplies the degree `j`
    !! polynomial
    INTEGER(I4B), INTENT(IN) :: k
    !! derivative order, `k >= 0`
    REAL(DFP) :: ans(SIZE(x))
    !! `k`th derivative of the series at each `x(i)`
  END FUNCTION LegendreGradientEvalSum4
END INTERFACE LegendreGradientEvalSum

!----------------------------------------------------------------------------
!                                                         LegendreTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Legendre coefficients from function values at
!   quadrature points.
!
! Computes the Legendre coefficients of degree 0 to `n` from the values
! of a function at the quadrature points `x`. The input `coeff` holds
! function values, not coefficients.
!
! Returns:
!   ans : REAL(DFP)(0:n) - modal coefficients, `ans(j)` belongs to
!     degree `j`
!
! Formula:
!   $$c_j=\frac{\sum_k w_k f_k p_j(x_k)}{\|p_j\|^2}$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreTransform_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreTransform_test_2.F90)
!   with several quadrature types
!
! See also: [[LegendreTransform_]], [[LegendreInvTransform]]

INTERFACE LegendreTransform
  MODULE PURE FUNCTION LegendreTransform1(n, coeff, x, w, &
                                          quadType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, the result has `n + 1` coefficients
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points
    !! the size is the number of quadrature points, at least `n + 1`
    REAL(DFP), INTENT(IN) :: x(0:)
    !! quadrature points, same size as `coeff`
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, same size as `coeff`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `qp%Gauss`, `qp%GaussLobatto`, `qp%GaussRadau`,
    !! `qp%GaussRadauLeft` or `qp%GaussRadauRight`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients
  END FUNCTION LegendreTransform1
END INTERFACE LegendreTransform

!----------------------------------------------------------------------------
!                                                 LegendreTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Legendre coefficients from function values at
!   quadrature points, into a preallocated array.
!
! Computes the Legendre coefficients of degree 0 to `n` from the values
! of a function at the quadrature points `x`. The routine evaluates the
! Legendre polynomials at `x` itself.
!
! The routine writes the coefficients to `ans(0:n)` and sets
! `tsize = n + 1`. It does not allocate `ans`.
!
! Formula:
!   $$c_j=\frac{\sum_k w_k f_k p_j(x_k)}{\|p_j\|^2}$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreTransform__test_1.F90)
!
! See also: [[LegendreTransform]]

INTERFACE LegendreTransform_
  MODULE PURE SUBROUTINE LegendreTransform1_(n, coeff, x, w, quadType, ans, &
                                             tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, the result has `n + 1` coefficients
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points
    !! the size is the number of quadrature points, at least `n + 1`
    REAL(DFP), INTENT(IN) :: x(0:)
    !! quadrature points, same size as `coeff`
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, same size as `coeff`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `qp%Gauss`, `qp%GaussLobatto`, `qp%GaussRadau`,
    !! `qp%GaussRadauLeft` or `qp%GaussRadauRight`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, `ans(j)` belongs to degree `j`
    !! `SIZE(ans)` must be at least `n + 1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n + 1`
  END SUBROUTINE LegendreTransform1_
END INTERFACE LegendreTransform_

!----------------------------------------------------------------------------
!                                                          LegendreTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Legendre coefficients from function values and
!   precomputed polynomial values.
!
! Computes the Legendre coefficients of degree 0 to `n` from the values
! of a function at quadrature points. The caller passes the values of the
! Legendre polynomials at the same points in `PP`.
!
! The routine writes the coefficients to `ans(0:n)` and sets
! `tsize = n + 1`. It does not allocate `ans`.
!
! @note
! Take the case where `quadType` is `qp%GaussLobatto` and there are
! `n + 1` points. Then the routine divides the degree `n` sum by `2 / n`.
! It does not use the usual squared norm of `p_n`.
! For `n = 0`, it uses the usual squared norm.
! @endnote
!
! Formula:
!   $$c_j=\frac{\sum_k w_k f_k p_j(x_k)}{\|p_j\|^2}$$
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreTransform__test_2.F90)
! - [test 3](|base|LegendrePolynomialUtility/examples/LegendreTransform__test_3.F90)
!   with `n = 0`
!
! See also: [[LegendreTransform]], [[LegendreEvalAll]]

INTERFACE LegendreTransform_
  MODULE PURE SUBROUTINE LegendreTransform4_(n, coeff, PP, w, quadType, ans, &
                                             tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, the result has `n + 1` coefficients
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points
    !! the size is the number of quadrature points
    REAL(DFP), INTENT(IN) :: PP(0:, 0:)
    !! Legendre polynomial values at the quadrature points.
    !! `PP(k, j)` is the polynomial of degree `j` at point `k`.
    !! Rows match quadrature points.
    !! It has at least `n + 1` columns.
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, one per quadrature point
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `qp%Gauss`, `qp%GaussLobatto`, `qp%GaussRadau`,
    !! `qp%GaussRadauLeft` or `qp%GaussRadauRight`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, `ans(j)` belongs to degree `j`
    !! `SIZE(ans)` must be at least `n + 1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n + 1`
  END SUBROUTINE LegendreTransform4_
END INTERFACE LegendreTransform_

!----------------------------------------------------------------------------
!                                                          LegendreTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Legendre coefficients of a function.
!
! Expands the function `f`, defined on the interval `[x1, x2]`, in
! Legendre polynomials of degree 0 to `n`.
!
! 1. It builds the `n + 1` quadrature points of type `quadType` on
!    `[-1, 1]`.
! 2. It maps the points to `[x1, x2]` and evaluates `f` there.
! 3. It projects the values onto the Legendre basis.
!
! Returns:
!   ans : REAL(DFP)(0:n) - modal coefficients, `ans(j)` belongs to
!     degree `j`
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreTransform_test_2.F90)
!
! See also: [[LegendreTransform_]], [[LegendreInvTransform]]

INTERFACE LegendreTransform
  MODULE FUNCTION LegendreTransform3(n, f, quadType, x1, x2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable, defined on `[x1, x2]`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `qp%Gauss`, `qp%GaussLobatto`, `qp%GaussRadau`,
    !! `qp%GaussRadauLeft` or `qp%GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left and right end of the interval of `f`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients
  END FUNCTION LegendreTransform3
END INTERFACE LegendreTransform

!----------------------------------------------------------------------------
!                                                 LegendreTransform@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Legendre coefficients of a function into a
!   preallocated array.
!
! Expands the function `f`, defined on the interval `[x1, x2]`, in
! Legendre polynomials of degree 0 to `n`.
!
! 1. It builds the `n + 1` quadrature points of type `quadType` on
!    `[-1, 1]`.
! 2. It maps the points to `[x1, x2]` and evaluates `f` there.
! 3. It projects the values onto the Legendre basis.
!
! The routine writes the coefficients to `ans(0:n)` and sets
! `tsize = n + 1`. It does not allocate `ans`.
!
! Examples
!
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreTransform__test_2.F90)
! - [test 3](|base|LegendrePolynomialUtility/examples/LegendreTransform__test_3.F90)
!   with `n = 0` and the one point Radau rule
!
! See also: [[LegendreTransform]]

INTERFACE LegendreTransform_
  MODULE SUBROUTINE LegendreTransform3_(n, f, quadType, x1, x2, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable, defined on `[x1, x2]`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type: `qp%Gauss`, `qp%GaussLobatto`, `qp%GaussRadau`,
    !! `qp%GaussRadauLeft` or `qp%GaussRadauRight`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! left and right end of the interval of `f`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, `ans(j)` belongs to degree `j`
    !! `SIZE(ans)` must be at least `n + 1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `n + 1`
  END SUBROUTINE LegendreTransform3_
END INTERFACE LegendreTransform_

!----------------------------------------------------------------------------
!                                                       LegendreInvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a Legendre expansion at one point.
!
! Computes the value of the expansion with modal coefficients `coeff` at
! the point `x`. This is the inverse of [[LegendreTransform]].
!
! Returns:
!   ans : REAL(DFP) - value of the expansion at `x`
!
! Formula:
!   $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreInvTransform_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreInvTransform_test_2.F90)
!   with a round trip through `LegendreTransform`
!
! See also: [[LegendreTransform]]

INTERFACE LegendreInvTransform
  MODULE PURE FUNCTION LegendreInvTransform1(n, coeff, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the Legendre polynomial
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `n + 1` values, `coeff(j)` belongs to degree `j`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! value of the expansion at `x`
  END FUNCTION LegendreInvTransform1
END INTERFACE LegendreInvTransform

!----------------------------------------------------------------------------
!                                                      LegendreInvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a Legendre expansion at many points.
!
! Computes the value of the expansion with modal coefficients `coeff` at
! every point of `x`. This is the inverse of [[LegendreTransform]].
!
! Returns:
!   ans : REAL(DFP) - value of the expansion at each `x(i)`
!
! Formula:
!   $$y(x)=\sum_{j=0}^{n}c_j p_j(x)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreInvTransform_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreInvTransform_test_2.F90)
!   with a round trip through `LegendreTransform`
!
! See also: [[LegendreTransform]]

INTERFACE LegendreInvTransform
  MODULE PURE FUNCTION LegendreInvTransform2(n, coeff, x) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the Legendre polynomial
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `n + 1` values, `coeff(j)` belongs to degree `j`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! value of the expansion at each point of `x`
  END FUNCTION LegendreInvTransform2
END INTERFACE LegendreInvTransform

!----------------------------------------------------------------------------
!                                                     LegendreGradientCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Convert Legendre coefficients of a function to those of its
!   first derivative.
!
! Takes the coefficients of a function in the Legendre basis. Returns the
! coefficients of its first derivative in the same basis.
!
! The result has `n + 1` entries. The last entry, `ans(n)`, is always
! zero, because the derivative has degree `n - 1`.
!
! Returns:
!   ans : REAL(DFP) - coefficients of the derivative, indices 0 to `n`
!
! Formula:
!   $$\sum_{j=0}^{n}d_j p_j(x)=\sum_{j=0}^{n}c_j p_j'(x)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreGradientCoeff_test_1.F90)
!
! See also: [[LegendreTransform]]

INTERFACE LegendreGradientCoeff
  MODULE PURE FUNCTION LegendreGradientCoeff1(n, coeff) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
      !! order of the Legendre polynomial
    REAL(DFP), INTENT(IN) :: coeff(0:n)
      !! coefficients `c_j` of the function, for example from
      !! `LegendreTransform`
    REAL(DFP) :: ans(0:n)
      !! coefficients `d_j` of the derivative
  END FUNCTION LegendreGradientCoeff1
END INTERFACE LegendreGradientCoeff

!----------------------------------------------------------------------------
!                                                           LegendreDMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the nodal first derivative matrix.
!
! Returns the matrix `D` that differentiates a function known at the
! quadrature points `x`. Multiplying `D` by the nodal values gives the
! nodal values of the first derivative.
!
! Pass the `n + 1` points of the quadrature rule in the order the rule
! returned them. The points must match `quadType`.
!
! The routine supports only `qp%Gauss` and `qp%GaussLobatto`. For any
! other `quadType`, it returns a zero matrix. The function is `PURE`, so
! it prints no error.
!
! Changes:
! - 2026-12-09: an unsupported `quadType` gives a zero matrix. Before,
!   `ans` was left unassigned.
!
! Returns:
!   ans : REAL(DFP)(0:n, 0:n) - the derivative matrix
!
! Formula:
!   $$f'(x_i)=\sum_{j=0}^{n}D_{ij} f(x_j)$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreDMatrix_test_1.F90)
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreDMatrix_test_2.F90)
! - [test 3](|base|LegendrePolynomialUtility/examples/LegendreDMatrix_test_3.F90)
!   unsupported `quadType`
!
! See also: [[LegendreDMatEvenOdd]]

INTERFACE LegendreDMatrix
  MODULE PURE FUNCTION LegendreDMatrix1(n, x, quadType) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
      !! interpolation degree, `x` holds `n + 1` points
    REAL(DFP), INTENT(IN) :: x(0:n)
      !! quadrature points
    INTEGER(I4B), INTENT(IN) :: quadType
      !! quadrature type, `qp%Gauss` or `qp%GaussLobatto`
    REAL(DFP) :: ans(0:n, 0:n)
      !! derivative matrix
  END FUNCTION LegendreDMatrix1
END INTERFACE LegendreDMatrix

!----------------------------------------------------------------------------
!                                                       LegendreDMatEvenOdd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Split a nodal derivative matrix into even and odd blocks.
!
! Combines each column `j` of `D` with its mirror column `n - j`.
! The sum goes to the even block `e`.
! The difference goes to the odd block `o`.
!
! For odd `n`, let `m = (n-1)/2`. Both blocks have the shape
! `(0:m, 0:m)`.
!
! For even `n`, let `m = n/2`. The middle node `m` has no mirror pair.
! The even block has the shape `e(0:m-1, 0:m)`; its last column is
! `e(i,m) = D(i,m)`. The odd block has the shape `o(0:m, 0:m-1)`; its
! last row is `o(m,j) = D(m,j) - D(m,n-j)`.
!
! See [[UltrasphericalDMatEvenOdd]] for how to apply the blocks.
!
! Formula:
!   $$E_{ij}=D_{ij}+D_{i,n-j},\quad O_{ij}=D_{ij}-D_{i,n-j}$$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreDMatEvenOdd_test_1.F90)
!   with `n = 3`
!
! See also: [[LegendreDMatrix]]

INTERFACE LegendreDMatEvenOdd
  MODULE PURE SUBROUTINE LegendreDMatEvenOdd1(n, D, e, o)
    INTEGER(I4B), INTENT(IN) :: n
      !! order of the Legendre polynomial
    REAL(DFP), INTENT(IN) :: D(0:n, 0:n)
      !! nodal derivative matrix, size `n + 1` by `n + 1`
    REAL(DFP), INTENT(OUT) :: e(0:, 0:)
      !! even block, see the Description for its shape
    REAL(DFP), INTENT(OUT) :: o(0:, 0:)
      !! odd block, see the Description for its shape
  END SUBROUTINE LegendreDMatEvenOdd1
END INTERFACE LegendreDMatEvenOdd

!----------------------------------------------------------------------------
!                                                    LegendreLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Legendre polynomials of degree 0 to `n`
!   at one point.
!
! Returns the second derivatives of the Legendre polynomials of degree
! 0 to `n` at the point `x`.
! Entry `j` belongs to degree `j - 1`.
! The entries of degree 0 and 1 are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ P_k'' = (2k - 1) P_{k-1}' + P_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll_test_2.F90)
!
! See also: [[LegendreLaplacianEvalAll1_]], [[LegendreGradientEvalAll]]

INTERFACE LegendreLaplacianEvalAll
  MODULE PURE FUNCTION LegendreLaplacianEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! second derivatives, one value per degree
  END FUNCTION LegendreLaplacianEvalAll1
END INTERFACE LegendreLaplacianEvalAll

!----------------------------------------------------------------------------
!                                                   LegendreLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Legendre polynomials of degree 0 to `n`
!   at one point, into a given vector.
!
! Writes the second derivatives of the Legendre polynomials of degree
! 0 to `n` at the point `x` into `ans(1:tsize)`.
! Entry `j` belongs to degree `j - 1`.
! The entries of degree 0 and 1 are zero.
! The rest of `ans` is not changed.
! If `n < 0`, `tsize` is 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ P_k'' = (2k - 1) P_{k-1}' + P_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll__test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll__test_2.F90)
!
! See also: [[LegendreGradientEvalAll_]]

INTERFACE LegendreLaplacianEvalAll_
  MODULE PURE SUBROUTINE LegendreLaplacianEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! second derivatives, size at least `n + 1`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `n + 1`
  END SUBROUTINE LegendreLaplacianEvalAll1_
END INTERFACE LegendreLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                    LegendreLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Legendre polynomials of degree 0 to `n`
!   at many points.
!
! Returns the second derivatives of the Legendre polynomials of degree
! 0 to `n` at each point of `x`.
! Row `i` belongs to the point `x(i)`.
! Column `j` belongs to degree `j - 1`.
! The columns of degree 0 and 1 are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ P_k'' = (2k - 1) P_{k-1}' + P_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll_test_2.F90)
!
! See also: [[LegendreLaplacianEvalAll2_]]

INTERFACE LegendreLaplacianEvalAll
  MODULE PURE FUNCTION LegendreLaplacianEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! second derivatives, one row per point, one column per degree
  END FUNCTION LegendreLaplacianEvalAll2
END INTERFACE LegendreLaplacianEvalAll

!----------------------------------------------------------------------------
!                                                   LegendreLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of Legendre polynomials of degree 0 to `n`
!   at many points, into a given matrix.
!
! Writes the second derivatives of the Legendre polynomials of degree
! 0 to `n` into `ans(1:nrow, 1:ncol)`.
! Row `i` belongs to the point `x(i)`.
! Column `j` belongs to degree `j - 1`.
! The columns of degree 0 and 1 are zero.
! The rest of `ans` is not changed.
! If `n < 0`, `nrow` and `ncol` are 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ P_k'' = (2k - 1) P_{k-1}' + P_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll__test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEvalAll__test_2.F90)
!
! See also: [[LegendreGradientEvalAll_]]

INTERFACE LegendreLaplacianEvalAll_
  MODULE PURE SUBROUTINE LegendreLaplacianEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! second derivatives, size at least `SIZE(x)` by `n + 1`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `SIZE(x)`
    !! `ncol` is the number of columns written, `n + 1`
  END SUBROUTINE LegendreLaplacianEvalAll2_
END INTERFACE LegendreLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                      LegendreLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the degree `n` Legendre polynomial at
!   one point.
!
! Returns the second derivative of the Legendre polynomial of degree
! `n` at the point `x`.
! For `n < 2`, the result is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ P_k'' = (2k - 1) P_{k-1}' + P_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEval_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEval_test_2.F90)
!
! See also: [[LegendreGradientEval]]

INTERFACE LegendreLaplacianEval
  MODULE PURE FUNCTION LegendreLaplacianEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! second derivative at `x`
  END FUNCTION LegendreLaplacianEval1
END INTERFACE LegendreLaplacianEval

!----------------------------------------------------------------------------
!                                                      LegendreLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the degree `n` Legendre polynomial at
!   many points.
!
! Returns the second derivative of the Legendre polynomial of degree
! `n` at each point of `x`.
! For `n < 2`, the result is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ P_k'' = (2k - 1) P_{k-1}' + P_{k-2}'' $$
!
! Examples
!
! - [test 1](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEval_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|LegendrePolynomialUtility/examples/LegendreLaplacianEval_test_2.F90)
!
! See also: [[LegendreGradientEval]]

INTERFACE LegendreLaplacianEval
  MODULE PURE FUNCTION LegendreLaplacianEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! second derivatives, one value per point
  END FUNCTION LegendreLaplacianEval2
END INTERFACE LegendreLaplacianEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LegendrePolynomialUtility

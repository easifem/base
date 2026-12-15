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
! summary: First kind Chebyshev polynomial utilities.
!
! This module works with the Chebyshev polynomials of the first kind,
! `T_n`. It gives their recurrence coefficients, norms, quadrature rules,
! values, derivatives and transforms.
!
! Quadrature weights include the singular Chebyshev weight.
!
! Formula:
!   $$T_n(\cos\theta)=\cos(n\theta),\quad w(x)=(1-x^2)^{-1/2}$$

MODULE Chebyshev1PolynomialUtility
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Chebyshev1Alpha
PUBLIC :: Chebyshev1Beta
PUBLIC :: GetChebyshev1RecurrenceCoeff
PUBLIC :: GetChebyshev1RecurrenceCoeff2
PUBLIC :: Chebyshev1LeadingCoeff
PUBLIC :: Chebyshev1LeadingCoeffRatio
PUBLIC :: Chebyshev1NormSQR
PUBLIC :: Chebyshev1NormSQR2
PUBLIC :: Chebyshev1NormSQRRatio
PUBLIC :: Chebyshev1JacobiMatrix
PUBLIC :: Chebyshev1GaussQuadrature
PUBLIC :: Chebyshev1JacobiRadauMatrix
PUBLIC :: Chebyshev1GaussRadauQuadrature
PUBLIC :: Chebyshev1JacobiLobattoMatrix
PUBLIC :: Chebyshev1GaussLobattoQuadrature
PUBLIC :: Chebyshev1Zeros
PUBLIC :: Chebyshev1Quadrature
PUBLIC :: Chebyshev1Eval
PUBLIC :: Chebyshev1EvalAll
PUBLIC :: Chebyshev1EvalAll_
PUBLIC :: Chebyshev1MonomialExpansionAll
PUBLIC :: Chebyshev1MonomialExpansion
PUBLIC :: Chebyshev1GradientEvalAll
PUBLIC :: Chebyshev1GradientEvalAll_
PUBLIC :: Chebyshev1GradientEval
PUBLIC :: Chebyshev1LaplacianEvalAll
PUBLIC :: Chebyshev1LaplacianEvalAll_
PUBLIC :: Chebyshev1LaplacianEval
PUBLIC :: Chebyshev1EvalSum
PUBLIC :: Chebyshev1GradientEvalSum
PUBLIC :: Chebyshev1Transform
PUBLIC :: Chebyshev1Transform_
PUBLIC :: Chebyshev1InvTransform
PUBLIC :: Chebyshev1GradientCoeff
PUBLIC :: Chebyshev1DMatrix
PUBLIC :: Chebyshev1DMatEvenOdd

!----------------------------------------------------------------------------
!                                                        Chebyshev1Alpha
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the diagonal recurrence coefficient of the monic family.
!
! Returns the coefficient `alpha_n` of the monic three term recurrence.
! The result is always zero, because the polynomials are symmetric.
!
! Returns:
!   ans : REAL(DFP) - the coefficient `alpha_n`, equal to 0
!
! Formula:
!   $$\pi_{n+1}=(x-\alpha_n)\pi_n-\beta_n\pi_{n-1}$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Alpha_test_1.F90)
!
! See also: [[Chebyshev1Beta]], [[GetChebyshev1RecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1Alpha(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of Chebyshev1 polynomial
    REAL(DFP) :: ans
    !! answer
  END FUNCTION Chebyshev1Alpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Chebyshev1Beta
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the beta recurrence coefficient of the monic family.
!
! Returns the coefficient `beta_n` of the monic three term recurrence.
!
! The values are:
!
! - `n = 0`: `pi`, the integral of the weight over [-1, 1].
! - `n = 1`: `1/2`.
! - `n >= 2`: `1/4`.
!
! Returns:
!   ans : REAL(DFP) - the coefficient `beta_n`
!
! Formula:
!   $$\beta_0=\int_{-1}^{1}w(x)\,dx=\pi$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Beta_test_1.F90)
!
! See also: [[Chebyshev1Alpha]], [[GetChebyshev1RecurrenceCoeff]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1Beta(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of Chebyshev1 polynomial
    REAL(DFP) :: ans
    !! answer
  END FUNCTION Chebyshev1Beta
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetChebyshev1RecurrenceCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the recurrence coefficients of the monic family.
!
! Fills `alphaCoeff` and `betaCoeff` with the first `n` coefficients
! of the monic three term recurrence. Both arrays start at index zero.
!
! The values are:
!
! - `alphaCoeff` is zero everywhere.
! - `betaCoeff(0)` is `pi`, the integral of the weight.
! - `betaCoeff(1)` is `1/2`.
! - `betaCoeff(2:)` is `1/4`.
!
! If `n` is not positive, the routine does nothing.
!
! Formula:
!   $$\pi_{j+1}=(x-\alpha_j)\pi_j-\beta_j\pi_{j-1}$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/GetChebyshev1RecurrenceCoeff_test_1.F90)
!
! See also: [[Chebyshev1Alpha]], [[Chebyshev1Beta]]

INTERFACE
  MODULE PURE SUBROUTINE GetChebyshev1RecurrenceCoeff(n, alphaCoeff, &
    & betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, use `n >= 1`
    REAL(DFP), INTENT(OUT) :: alphaCoeff(0:n - 1)
    !! diagonal coefficients `alpha_j`, `j = 0, ..., n-1`
    REAL(DFP), INTENT(OUT) :: betaCoeff(0:n - 1)
    !! beta coefficients `beta_j`; `betaCoeff(0)` is `pi`
  END SUBROUTINE GetChebyshev1RecurrenceCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetChebyshev1RecurrenceCoeff2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the standard three term recurrence coefficients.
!
! Fills `A`, `B` and `C` with the first `n` coefficients of the
! recurrence `T_{j+1} = (A_j x + B_j) T_j - C_j T_{j-1}`.
! The arrays start at index zero.
!
! The values are:
!
! - `A(0)` is 1, since `T_1 = x T_0`.
! - `A(1:)` is 2.
! - `B` is 0 and `C` is 1 at every index.
!
! With `T_{-1} = 0`, the recurrence gives `T_1` from index 0.
! If `n` is not positive, the routine does nothing.
!
! Formula:
!   $$T_{j+1}=(A_j x+B_j)T_j-C_jT_{j-1}$$
!
! Changes:
!   2026-12-09 - `A(0)` is 1; it was 2 before
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/GetChebyshev1RecurrenceCoeff2_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/GetChebyshev1RecurrenceCoeff2_test_2.F90)
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/GetChebyshev1RecurrenceCoeff2_test_3.F90)
!
! See also: [[GetChebyshev1RecurrenceCoeff]]

INTERFACE
  MODULE PURE SUBROUTINE GetChebyshev1RecurrenceCoeff2(n, A, B, C)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of coefficients, use `n >= 1`
    REAL(DFP), INTENT(OUT) :: A(0:n - 1)
    !! multiplier of `x`, size `n`; `A(0)` is 1, the rest is 2
    REAL(DFP), INTENT(OUT) :: B(0:n - 1)
    !! constant term, size `n`; every entry is 0
    REAL(DFP), INTENT(OUT) :: C(0:n - 1)
    !! multiplier of the previous polynomial, size `n`; every entry is 1
  END SUBROUTINE GetChebyshev1RecurrenceCoeff2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Chebyshev1LeadingCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the leading coefficient of `T_n`.
!
! Returns the coefficient of `x^n` in `T_n`.
! It is 1 for `n = 0` and `2^(n-1)` for `n >= 1`.
!
! Returns:
!   ans : REAL(DFP) - the leading coefficient of `T_n`
!
! Formula:
!   $$T_n(x)=k_n x^n+\cdots$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LeadingCoeff_test_1.F90)
!
! See also: [[Chebyshev1LeadingCoeffRatio]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1LeadingCoeff(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of Chebyshev1 polynomial
    REAL(DFP) :: ans
    !! answer
  END FUNCTION Chebyshev1LeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!                                               Chebyshev1LeadingCoeffRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of consecutive leading coefficients.
!
! Returns `k_{n+1} / k_n`, where `k_n` is the leading coefficient
! of `T_n`. The result is 1 for `n = 0` and 2 for `n >= 1`.
!
! Returns:
!   ans : REAL(DFP) - the ratio `k_{n+1} / k_n`
!
! Formula:
!   $$r_n=k_{n+1}/k_n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LeadingCoeffRatio_test_1.F90)
!
! See also: [[Chebyshev1LeadingCoeff]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1LeadingCoeffRatio(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of Chebyshev1 polynomial
    REAL(DFP) :: ans
    !! answer
  END FUNCTION Chebyshev1LeadingCoeffRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Chebyshev1NormSQR
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the weighted squared norm of `T_n`.
!
! The norm uses the Chebyshev weight on [-1, 1].
! The result is `pi` for `n = 0` and `pi/2` for `n >= 1`.
!
! Returns:
!   ans : REAL(DFP) - the squared norm `h_n`
!
! Formula:
!   $$h_n=\int_{-1}^{1}T_n(x)^2w(x)\,dx$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1NormSQR_test_1.F90)
!
! See also: [[Chebyshev1NormSQR2]], [[Chebyshev1NormSQRRatio]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1NormSQR(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! squared norm `h_n`
  END FUNCTION Chebyshev1NormSQR
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Chebyshev1NormSQR2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the weighted squared norms of `T_0` to `T_n`.
!
! The result holds `h_0` to `h_n`, indexed from zero.
! The first entry is `pi`. Every other entry is `pi/2`.
!
! Returns:
!   ans : REAL(DFP) - the squared norms, with `SIZE(ans) = n + 1`
!
! Formula:
!   $$h_j=\int_{-1}^{1}T_j(x)^2w(x)\,dx,\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1NormSQR2_test_1.F90)
!
! See also: [[Chebyshev1NormSQR]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1NormSQR2(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, use `n >= 0`
    REAL(DFP) :: ans(0:n)
    !! squared norms `h_0` to `h_n`
  END FUNCTION Chebyshev1NormSQR2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Chebyshev1NormSQRRatio
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the ratio of consecutive squared norms.
!
! The routine returns `h_{n+1} / h_n`.
! The result is `1/2` for `n = 0`, since `h_0 = pi` and `h_1 = pi/2`.
! The result is 1 for `n >= 1`.
!
! Returns:
!   ans : REAL(DFP) - the ratio, `1/2` for `n = 0` and 1 otherwise
!
! Changes:
!   2026-12-09 - returns `1/2` for `n = 0`; it returned 1 before
!
! Formula:
!   $$r_n=h_{n+1}/h_n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1NormSQRRatio_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1NormSQRRatio_test_2.F90)
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1NormSQRRatio_test_3.F90)
!
! See also: [[Chebyshev1NormSQR]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1NormSQRRatio(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, use `n >= 0`
    REAL(DFP) :: ans
    !! ratio of squared norms `h_{n+1} / h_n`
  END FUNCTION Chebyshev1NormSQRRatio
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Chebyshev1JacobiMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Gauss Jacobi matrix.
!
! Builds the Jacobi matrix for the Gauss rule with `n` nodes.
! The diagonal goes to `D` and the off diagonal goes to `E`.
! The eigenvalues of the matrix are the Gauss nodes.
!
! The routine can also return the recurrence coefficients of the monic
! polynomials.
!
! Formula:
! $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1JacobiMatrix_test_1.F90)
!
! See also: [[Chebyshev1GaussQuadrature]]

INTERFACE
  MODULE PURE SUBROUTINE Chebyshev1JacobiMatrix(n, D, E, &
    & alphaCoeff, betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes, `n >= 1`
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! alpha recurrence coefficients of the monic polynomials, `0:n-1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! beta recurrence coefficients of the monic polynomials, `0:n-1`
  END SUBROUTINE Chebyshev1JacobiMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Chebyshev1GaussQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss quadrature nodes and weights.
!
! Computes `n` Gauss nodes for the first kind Chebyshev weight.
! The nodes are the zeros of the polynomial of degree `n`.
! They increase from left to right.
! Every weight equals `pi/n`.
!
! Formula:
! $$\int_{-1}^{1} f(x)w(x)\,dx\simeq\sum_i w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GaussQuadrature_test_1.F90)
!
! See also: [[Chebyshev1Quadrature]], [[Chebyshev1Zeros]],
! [[Chebyshev1JacobiMatrix]]

INTERFACE
  MODULE SUBROUTINE Chebyshev1GaussQuadrature(n, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of nodes, `n >= 1`
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature nodes, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n`
  END SUBROUTINE Chebyshev1GaussQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                               Chebyshev1JacobiRadauMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Radau Jacobi matrix.
!
! Builds the Jacobi matrix for the Gauss Radau rule with `n+1` nodes.
! The diagonal goes to `D` and the off diagonal goes to `E`.
! The routine replaces the last entries so that the endpoint `a` is an
! eigenvalue.
!
! The routine can also return the recurrence coefficients of the monic
! polynomials.
!
! Formula:
! $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1JacobiRadauMatrix_test_1.F90)
!
! See also: [[Chebyshev1GaussRadauQuadrature]]

INTERFACE
  MODULE PURE SUBROUTINE Chebyshev1JacobiRadauMatrix(a, n, D, E, alphaCoeff, &
    & betaCoeff)
    REAL(DFP), INTENT(IN) :: a
    !! fixed endpoint of the rule, -1 or +1
    INTEGER(I4B), INTENT(IN) :: n
    !! number of free nodes, `n >= 1`; the matrix has `n+1` rows
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n+1`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! alpha recurrence coefficients of the monic polynomials
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! beta recurrence coefficients of the monic polynomials
  END SUBROUTINE Chebyshev1JacobiRadauMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                            Chebyshev1GaussRadauQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss Radau quadrature nodes and weights.
!
! Computes `n+1` Gauss Radau nodes for the first kind Chebyshev weight.
! The nodes increase from left to right.
! A negative `a` includes the left endpoint, -1, as a node.
! Any other `a` includes the right endpoint, +1.
!
! The weights include the weight function of the family.
! The weight `wt(i)` belongs to the node `pt(i)`.
! The fixed endpoint has the weight `pi/(2n+1)`.
! All other nodes have the weight `2*pi/(2n+1)`.
! The weights sum to `pi`.
!
! Changes:
! - 2026-12-09: fixed the weights; they were half the correct value,
!   and the halved weight was always `wt(1)`.
!
! Formula:
! $$\int_{-1}^{1} f(x)w(x)\,dx\simeq\sum_i w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GaussRadauQuadrature_test_1.F90)
!   with `a = -1`
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GaussRadauQuadrature_test_2.F90)
!   with `a = 1`
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GaussRadauQuadrature_test_3.F90)
!   exact weights with `a = -1`
!
! See also: [[Chebyshev1Quadrature]], [[Chebyshev1JacobiRadauMatrix]]

INTERFACE
  MODULE SUBROUTINE Chebyshev1GaussRadauQuadrature(a, n, pt, wt)
    REAL(DFP), INTENT(IN) :: a
    !! fixed endpoint of the rule, -1 or +1
    INTEGER(I4B), INTENT(IN) :: n
    !! number of free nodes, `n >= 1`; the rule has `n+1` nodes
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature nodes, size `n+1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n+1`
  END SUBROUTINE Chebyshev1GaussRadauQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                             Chebyshev1JacobiLobattoMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the symmetric tridiagonal Lobatto Jacobi matrix.
!
! Builds the Jacobi matrix for the Gauss Lobatto rule with `n+2` nodes.
! The diagonal goes to `D` and the off diagonal goes to `E`.
! The routine replaces the last entries so that both endpoints are
! eigenvalues.
!
! The routine can also return the recurrence coefficients of the monic
! polynomials.
!
! Formula:
! $$J_{i,i}=\alpha_{i-1},\quad J_{i,i+1}=\sqrt{\beta_i}$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1JacobiLobattoMatrix_test_1.F90)
!
! See also: [[Chebyshev1GaussLobattoQuadrature]]

INTERFACE
  MODULE PURE SUBROUTINE Chebyshev1JacobiLobattoMatrix(n, D, E, alphaCoeff, &
    & betaCoeff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of free nodes, `n >= 1`; the matrix has `n+2` rows
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal of the matrix, size `n+2`
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal of the matrix, size `n+1`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alphaCoeff(0:)
    !! alpha recurrence coefficients of the monic polynomials
    REAL(DFP), OPTIONAL, INTENT(OUT) :: betaCoeff(0:)
    !! beta recurrence coefficients of the monic polynomials
  END SUBROUTINE Chebyshev1JacobiLobattoMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                            Chebyshev1GaussLobattoQuadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute Gauss Lobatto quadrature nodes and weights.
!
! Computes `n+2` Gauss Lobatto nodes for the first kind Chebyshev weight.
! The nodes increase from -1 to +1. Both endpoints are nodes.
! The weights include the weight function of the family.
! The weight `wt(i)` belongs to the node `pt(i)`.
!
! For `n < 0`, the routine prints an error with `ErrorMsg` and sets
! `pt` and `wt` to zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives an error and zero output. Before, it
!   divided by zero and gave NaN and infinity.
!
! Formula:
! $$\int_{-1}^{1} f(x)w(x)\,dx\simeq\sum_i w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GaussLobattoQuadrature_test_1.F90)
!
! See also: [[Chebyshev1Quadrature]], [[Chebyshev1JacobiLobattoMatrix]]

INTERFACE
  MODULE SUBROUTINE Chebyshev1GaussLobattoQuadrature(n, pt, wt)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of free nodes, `n >= 0`; the rule has `n+2` nodes
    REAL(DFP), INTENT(OUT) :: pt(:)
    !! quadrature nodes, size `n+2`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(:)
    !! quadrature weights, size `n+2`
  END SUBROUTINE Chebyshev1GaussLobattoQuadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Chebyshev1Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the zeros of the Chebyshev polynomial of degree n.
!
! Returns the `n` zeros of the first kind Chebyshev polynomial of
! degree `n`. The zeros increase from left to right.
!
! Returns:
!   ans : REAL(DFP)(n) - the zeros
!
! Formula:
! $$z_i=-\cos\left(\frac{(2i-1)\pi}{2n}\right),\quad 1\le i\le n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Zeros_test_1.F90)
!
! See also: [[Chebyshev1GaussQuadrature]]

INTERFACE
  MODULE FUNCTION Chebyshev1Zeros(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial and number of zeros, `n >= 1`
    REAL(DFP) :: ans(n)
    !! the zeros
  END FUNCTION Chebyshev1Zeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Chebyshev1Quadrature
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute the nodes and weights of a selected quadrature rule.
!
! Computes `n` quadrature nodes for the first kind Chebyshev weight.
! The nodes increase from left to right.
! The weights include the weight function of the family.
!
! `quadType` selects the rule. Use one of these constants of `GlobalData`.
!
! - `Gauss`: `n` nodes, all inside the interval.
! - `GaussRadauLeft`: `n` nodes. The first node is -1.
! - `GaussRadauRight`: `n` nodes. The last node is +1.
! - `GaussLobatto`: `n` nodes. The first is -1 and the last is +1.
!
! The constant `GaussRadau` selects the same rule as `GaussRadauLeft`.
! For any other `quadType`, the routine prints an error with `ErrorMsg`
! and sets `pt` and `wt` to zero.
!
! If `onlyInside` is true, the routine leaves out the endpoints of the
! Radau and Lobatto rules. It still returns `n` nodes, all inside the
! interval. This option has no effect on `Gauss`.
! The argument `wt` is optional for every rule.
!
! `GaussLobatto` needs `n >= 2`, unless `onlyInside` is true.
! For `n < 2`, the routine prints an error and sets `pt` and `wt` to
! zero.
!
! Changes:
! - 2026-12-09: an unsupported `quadType` gives an error and zero
!   output. Before, `pt` and `wt` were left undefined.
! - 2026-12-09: `GaussLobatto` with `n < 2` gives an error and zero
!   output. Before, `n = 1` gave NaN and infinity.
!
! Formula:
! $$\int_{-1}^{1} f(x)w(x)\,dx\simeq\sum_i w_i f(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Quadrature_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Quadrature_test_2.F90)
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Quadrature_test_3.F90)
!   `onlyInside` without `wt`
! - [test 4](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Quadrature_test_4.F90)
!   unsupported `quadType`
! - [test 5](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Quadrature_test_5.F90)
!   `GaussLobatto` with one point
!
! See also: [[Chebyshev1GaussQuadrature]],
! [[Chebyshev1GaussRadauQuadrature]], [[Chebyshev1GaussLobattoQuadrature]]

INTERFACE
  MODULE SUBROUTINE Chebyshev1Quadrature(n, pt, wt, quadType, onlyInside)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of quadrature points
    REAL(DFP), INTENT(OUT) :: pt(n)
    !! quadrature nodes, size `n`
    REAL(DFP), OPTIONAL, INTENT(OUT) :: wt(n)
    !! quadrature weights, size `n`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! rule: `Gauss`, `GaussRadau`, `GaussRadauLeft`, `GaussRadauRight`
    !! or `GaussLobatto`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyInside
    !! if true, leave out the endpoints; default `.FALSE.`
  END SUBROUTINE Chebyshev1Quadrature
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Chebyshev1Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one polynomial at a point.
!
! Evaluates the first kind Chebyshev polynomial of degree `n` at `x`.
! If `n` is negative, the result is zero.
!
! Returns:
!   ans : REAL(DFP) - the value of the polynomial at `x`
!
! Formula:
! $$y=T_n(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Eval_test_1.F90)
!
! See also: [[Chebyshev1Eval2]]

INTERFACE Chebyshev1Eval
  MODULE PURE FUNCTION Chebyshev1Eval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP) :: ans
    !! value of the polynomial at `x`
  END FUNCTION Chebyshev1Eval1
END INTERFACE Chebyshev1Eval

!----------------------------------------------------------------------------
!                                                          Chebyshev1Eval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one polynomial at several points.
!
! Evaluates the first kind Chebyshev polynomial of degree `n` at each
! entry of `x`. If `n` is negative, all results are zero.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - the values of the polynomial at `x`
!
! Formula:
! $$y_i=T_n(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Eval_test_1.F90)
!
! See also: [[Chebyshev1Eval1]]

INTERFACE Chebyshev1Eval
  MODULE PURE FUNCTION Chebyshev1Eval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP) :: ans(SIZE(x))
    !! values of the polynomial at `x`
  END FUNCTION Chebyshev1Eval2
END INTERFACE Chebyshev1Eval

!----------------------------------------------------------------------------
!                                                         Chebyshev1EvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return polynomials through degree n at one point.
!
! Computes `T_0` to `T_n` at the point `x`.
! Entry `j+1` of the result holds degree `j`.
!
! Returns:
!   ans : REAL(DFP) - values at `x`, `n + 1` entries
!
! Formula:
!   $$Y_{j+1}=T_j(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalAll_test_2.F90)
!
! See also: [[Chebyshev1EvalAll1_]]

INTERFACE Chebyshev1EvalAll
  MODULE PURE FUNCTION Chebyshev1EvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(n + 1)
    !! values, `ans(j+1)` is `T_j` at `x`
  END FUNCTION Chebyshev1EvalAll1
END INTERFACE Chebyshev1EvalAll

!----------------------------------------------------------------------------
!                                                       Chebyshev1EvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n at one point.
!
! Computes `T_0` to `T_n` at the point `x`.
! Entry `j+1` of `ans` holds degree `j`.
!
! The routine writes only the first `tsize` entries of `ans`.
! The rest of `ans` stays unchanged.
!
! If `n < 0`, the routine writes nothing and `tsize` is zero.
!
! Formula:
!   $$Y_{j+1}=T_j(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalAll__test_2.F90)
!
! See also: [[Chebyshev1EvalAll1]]

INTERFACE Chebyshev1EvalAll_
  MODULE PURE SUBROUTINE Chebyshev1EvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1EvalAll1_
END INTERFACE Chebyshev1EvalAll_

!----------------------------------------------------------------------------
!                                                           Chebyshev1EvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return polynomials through degree n at several points.
!
! Computes `T_0` to `T_n` at every point of `x`.
! Row `i` of the result belongs to `x(i)`.
! Column `j+1` holds degree `j`.
!
! Returns:
!   ans : REAL(DFP) - values, size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$Y_{i,j+1}=T_j(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalAll_test_1.F90)
!
! See also: [[Chebyshev1EvalAll2_]]

INTERFACE Chebyshev1EvalAll
  MODULE PURE FUNCTION Chebyshev1EvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! values, `ans(i, j+1)` is `T_j` at `x(i)`
  END FUNCTION Chebyshev1EvalAll2
END INTERFACE Chebyshev1EvalAll

!----------------------------------------------------------------------------
!                                                         ChebyshevEvalAll2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n at several points.
!
! Computes `T_0` to `T_n` at every point of `x`.
! Row `i` of `ans` belongs to `x(i)`.
! Column `j+1` holds degree `j`.
!
! The routine writes only the first `nrow` rows and `ncol` columns of
! `ans`. The rest of `ans` stays unchanged.
!
! If `n < 0`, the routine writes nothing. Then `nrow` and `ncol` are zero.
!
! Formula:
!   $$Y_{i,j+1}=T_j(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalAll__test_1.F90)
!
! See also: [[Chebyshev1EvalAll2]]

INTERFACE Chebyshev1EvalAll_
  MODULE PURE SUBROUTINE Chebyshev1EvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values, needs at least `SIZE(x)` rows and `n + 1` columns
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written, equal to `SIZE(x)`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, equal to `n + 1`
  END SUBROUTINE Chebyshev1EvalAll2_
END INTERFACE Chebyshev1EvalAll_

!----------------------------------------------------------------------------
!                                             Chebyshev1MonomialExpansionAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the monomial coefficients of `T_0` to `T_n`.
!
! Writes each of `T_0` to `T_n` as a sum of powers of `x`.
! Column `j+1` holds the coefficients of `T_j`.
! Row `k+1` holds the coefficient of `x^k`.
!
! @note
! Use `n >= 0`. For `n < 0` the result is not set.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - coefficients, size `n + 1` by `n + 1`
!
! Formula:
!   $$T_j(x)=\sum_{k=0}^{j} C_{k+1,j+1}x^k$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1MonomialExpansionAll_test_1.F90)
!
! See also: [[Chebyshev1MonomialExpansion]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1MonomialExpansionAll(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP) :: ans(1:n + 1, 1:n + 1)
    !! coefficients, `ans(k+1, j+1)` multiplies `x^k` in `T_j`.
    !! Entries with `k > j` are zero.
  END FUNCTION Chebyshev1MonomialExpansionAll
END INTERFACE

!----------------------------------------------------------------------------
!                                             Chebyshev1MonomialExpansion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the monomial coefficients of `T_n`.
!
! Writes `T_n` as a sum of powers of `x`.
! Entry `k+1` of the result is the coefficient of `x^k`.
!
! @note
! Use `n >= 0`. For `n < 0` the result is not set.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - coefficients, `n + 1` entries
!
! Formula:
!   $$T_n(x)=\sum_{k=0}^{n} c_{k+1}x^k$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1MonomialExpansion_test_1.F90)
!
! See also: [[Chebyshev1MonomialExpansionAll]]

INTERFACE
  MODULE PURE FUNCTION Chebyshev1MonomialExpansion(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP) :: ans(1:n + 1)
    !! coefficients in increasing power of `x`
  END FUNCTION Chebyshev1MonomialExpansion
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return first derivatives through degree n at one point.
!
! Computes the first derivatives of `T_0` to `T_n` at the point `x`.
! Entry `j+1` of the result holds degree `j`.
!
! Returns:
!   ans : REAL(DFP) - first derivatives, `n + 1` entries
!
! Formula:
!   $$Y_{j+1}=T_j'(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalAll_test_2.F90)
!
! See also: [[Chebyshev1GradientEvalAll1_]]

INTERFACE Chebyshev1GradientEvalAll
  MODULE PURE FUNCTION Chebyshev1GradientEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! first derivatives, `ans(j+1)` is the derivative of `T_j` at `x`
  END FUNCTION Chebyshev1GradientEvalAll1
END INTERFACE Chebyshev1GradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n at one point.
!
! Computes the first derivatives of `T_0` to `T_n` at the point `x`.
! Entry `j+1` of `ans` holds degree `j`.
!
! The routine writes only the first `tsize` entries of `ans`.
! The rest of `ans` stays unchanged.
!
! If `n < 0`, the routine writes nothing and `tsize` is zero.
!
! Formula:
!   $$Y_{j+1}=T_j'(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalAll__test_2.F90)
!
! See also: [[Chebyshev1GradientEvalAll1]]

INTERFACE Chebyshev1GradientEvalAll_
  MODULE PURE SUBROUTINE Chebyshev1GradientEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! first derivatives, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1GradientEvalAll1_
END INTERFACE Chebyshev1GradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return first derivatives through degree n at several points.
!
! Computes the first derivatives of `T_0` to `T_n` at every point of `x`.
! Row `i` of the result belongs to `x(i)`.
! Column `j+1` holds degree `j`.
!
! Returns:
!   ans : REAL(DFP) - first derivatives, size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$Y_{i,j+1}=T_j'(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalAll_test_1.F90)
!
! See also: [[Chebyshev1GradientEvalAll2_]]

INTERFACE Chebyshev1GradientEvalAll
  MODULE PURE FUNCTION Chebyshev1GradientEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! first derivatives, `ans(i, j+1)` is the derivative of `T_j` at
    !! `x(i)`
  END FUNCTION Chebyshev1GradientEvalAll2
END INTERFACE Chebyshev1GradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n at several points.
!
! Computes the first derivatives of `T_0` to `T_n` at every point of `x`.
! Row `i` of `ans` belongs to `x(i)`.
! Column `j+1` holds degree `j`.
!
! The routine writes only the first `nrow` rows and `ncol` columns of
! `ans`. The rest of `ans` stays unchanged.
!
! If `n < 0`, the routine writes nothing. Then `nrow` and `ncol` are zero.
!
! Formula:
!   $$Y_{i,j+1}=T_j'(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalAll__test_1.F90)
!
! See also: [[Chebyshev1GradientEvalAll2]]

INTERFACE Chebyshev1GradientEvalAll_
  MODULE PURE SUBROUTINE Chebyshev1GradientEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! maximum polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! first derivatives, needs at least `SIZE(x)` rows and `n + 1` columns
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written, equal to `SIZE(x)`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, equal to `n + 1`
  END SUBROUTINE Chebyshev1GradientEvalAll2_
END INTERFACE Chebyshev1GradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the first derivative of `T_n` at one point.
!
! Returns the first derivative of the Chebyshev polynomial `T_n` at
! the point `x`. The result is zero for `n = 0`.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - first derivative of `T_n` at `x`
!
! Formula:
!   $$ans=T_n'(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEval_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEval_test_2.F90)
!   negative `n`
!
! See also: [[Chebyshev1GradientEval2]]

INTERFACE Chebyshev1GradientEval
  MODULE PURE FUNCTION Chebyshev1GradientEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! value of `T_n'(x)`
  END FUNCTION Chebyshev1GradientEval1
END INTERFACE Chebyshev1GradientEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the first derivative of `T_n` at several points.
!
! Returns the first derivative of the Chebyshev polynomial `T_n` at
! every point of `x`. Entry `i` of `ans` belongs to `x(i)`.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - first derivatives, `SIZE(x)` entries
!
! Formula:
!   $$ans_i=T_n'(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEval_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEval_test_2.F90)
!   negative `n`
!
! See also: [[Chebyshev1GradientEval1]]

INTERFACE Chebyshev1GradientEval
  MODULE PURE FUNCTION Chebyshev1GradientEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! values of `T_n'` at the points, `ans(i)` belongs to `x(i)`
  END FUNCTION Chebyshev1GradientEval2
END INTERFACE Chebyshev1GradientEval

!----------------------------------------------------------------------------
!                                                         Chebyshev1EvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a Chebyshev expansion at one point.
!
! Returns the sum of `coeff(j) * T_j(x)` for `j = 0` to `n`.
! The coefficient `coeff(j)` multiplies `T_j`.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - value of the expansion at `x`
!
! Formula:
!   $$ans=\sum_{j=0}^{n}c_j T_j(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalSum_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalSum_test_2.F90)
!
! See also: [[Chebyshev1EvalSum2]]

INTERFACE Chebyshev1EvalSum
  MODULE PURE FUNCTION Chebyshev1EvalSum1(n, x, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`, size `n + 1`
    REAL(DFP) :: ans
    !! value of the expansion at `x`
  END FUNCTION Chebyshev1EvalSum1
END INTERFACE Chebyshev1EvalSum

!----------------------------------------------------------------------------
!                                                         Chebyshev1EvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a Chebyshev expansion at several points.
!
! Returns the sum of `coeff(j) * T_j(x(i))` for each point `x(i)`.
! The coefficient `coeff(j)` multiplies `T_j`.
! Entry `i` of `ans` belongs to `x(i)`.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - values of the expansion, `SIZE(x)` entries
!
! Formula:
!   $$ans_i=\sum_{j=0}^{n}c_j T_j(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalSum_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1EvalSum_test_2.F90)
!
! See also: [[Chebyshev1EvalSum1]]

INTERFACE Chebyshev1EvalSum
  MODULE PURE FUNCTION Chebyshev1EvalSum2(n, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`, size `n + 1`
    REAL(DFP) :: ans(SIZE(x))
    !! values of the expansion, `ans(i)` belongs to `x(i)`
  END FUNCTION Chebyshev1EvalSum2
END INTERFACE Chebyshev1EvalSum

!----------------------------------------------------------------------------
!                                                   Chebyshev1GradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of an expansion at one point.
!
! Returns the first derivative of the sum of `coeff(j) * T_j` at the
! point `x`. The coefficient `coeff(j)` multiplies `T_j`.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - first derivative of the expansion at `x`
!
! Formula:
!   $$ans=\sum_{j=0}^{n}c_j T_j'(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalSum_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalSum_test_2.F90)
!
! See also: [[Chebyshev1GradientEvalSum2]]

INTERFACE Chebyshev1GradientEvalSum
  MODULE PURE FUNCTION Chebyshev1GradientEvalSum1(n, x, coeff) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`, size `n + 1`
    REAL(DFP) :: ans
    !! first derivative of the expansion at `x`
  END FUNCTION Chebyshev1GradientEvalSum1
END INTERFACE Chebyshev1GradientEvalSum

!----------------------------------------------------------------------------
!                                                  Chebyshev1GradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of an expansion at several points.
!
! Returns the first derivative of the sum of `coeff(j) * T_j` at
! every point of `x`. The coefficient `coeff(j)` multiplies `T_j`.
! Entry `i` of `ans` belongs to `x(i)`.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! Returns:
!   ans : REAL(DFP) - first derivatives, `SIZE(x)` entries
!
! Formula:
!   $$ans_i=\sum_{j=0}^{n}c_j T_j'(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalSum_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalSum_test_2.F90)
!
! See also: [[Chebyshev1GradientEvalSum1]]

INTERFACE Chebyshev1GradientEvalSum
  MODULE PURE FUNCTION Chebyshev1GradientEvalSum2(n, x, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`, size `n + 1`
    REAL(DFP) :: ans(SIZE(x))
    !! first derivatives, `ans(i)` belongs to `x(i)`
  END FUNCTION Chebyshev1GradientEvalSum2
END INTERFACE Chebyshev1GradientEvalSum

!----------------------------------------------------------------------------
!                                                   Chebyshev1GradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the kth derivative of an expansion at one point.
!
! Returns the `k`th derivative of the sum of `coeff(j) * T_j` at the
! point `x`. The coefficient `coeff(j)` multiplies `T_j`.
!
! If `k = 0`, the result is the expansion itself.
! If `k > n`, the result is zero.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! @note
! Use `k >= 0`. The routine does not check `k`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - `k`th derivative of the expansion at `x`
!
! Formula:
!   $$ans=\sum_{j=0}^{n}c_j T_j^{(k)}(x)$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalSum_test_2.F90)
!
! See also: [[Chebyshev1GradientEvalSum4]]

INTERFACE Chebyshev1GradientEvalSum
  MODULE PURE FUNCTION Chebyshev1GradientEvalSum3(n, x, coeff, k) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`, size `n + 1`
    INTEGER(I4B), INTENT(IN) :: k
    !! derivative order, `k >= 0`
    REAL(DFP) :: ans
    !! `k`th derivative of the expansion at `x`
  END FUNCTION Chebyshev1GradientEvalSum3
END INTERFACE Chebyshev1GradientEvalSum

!----------------------------------------------------------------------------
!                                                   Chebyshev1GradientEvalSum
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the kth derivative of an expansion at several points.
!
! Returns the `k`th derivative of the sum of `coeff(j) * T_j` at
! every point of `x`. The coefficient `coeff(j)` multiplies `T_j`.
! Entry `i` of `ans` belongs to `x(i)`.
!
! If `k = 0`, the result is the expansion itself.
! If `k > n`, the result is zero.
!
! If `n < 0`, the result is zero.
!
! Changes:
! - 2026-12-09: `n < 0` gives zero. Before, `ans` was not set.
!
! @note
! Use `k >= 0`. The routine does not check `k`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - `k`th derivatives, `SIZE(x)` entries
!
! Formula:
!   $$ans_i=\sum_{j=0}^{n}c_j T_j^{(k)}(x_i)$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientEvalSum_test_2.F90)
!
! See also: [[Chebyshev1GradientEvalSum3]]

INTERFACE Chebyshev1GradientEvalSum
  MODULE PURE FUNCTION Chebyshev1GradientEvalSum4(n, x, coeff, k) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`, size `n + 1`
    INTEGER(I4B), INTENT(IN) :: k
    !! derivative order, `k >= 0`
    REAL(DFP) :: ans(SIZE(x))
    !! `k`th derivatives, `ans(i)` belongs to `x(i)`
  END FUNCTION Chebyshev1GradientEvalSum4
END INTERFACE Chebyshev1GradientEvalSum

!----------------------------------------------------------------------------
!                                                         Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return modal coefficients from values at quadrature points.
!
! Computes the modal coefficients of the degree `n` expansion that
! matches the sampled values `coeff` at the quadrature points `x`.
! Entry `j` of `ans` is the coefficient of `T_j`.
!
! `coeff` holds function values at the points, not modal coefficients.
! Each coefficient is a weighted sum of `T_j(x) * coeff`, divided by the
! squared norm of `T_j`.
!
! If `quadType` is Gauss Lobatto and there are `n + 1` points, the
! last coefficient uses the norm `pi` instead.
!
! Returns:
!   ans : REAL(DFP) - modal coefficients, `n + 1` entries
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform_test_1.F90)
!
! See also: [[Chebyshev1Transform1_]]

INTERFACE Chebyshev1Transform
  MODULE PURE FUNCTION Chebyshev1Transform1(n, coeff, x, w, &
    &  quadType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! function values at the quadrature points
    REAL(DFP), INTENT(IN) :: x(0:n)
    !! quadrature points
    REAL(DFP), INTENT(IN) :: w(0:n)
    !! quadrature weights
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`,
    !! it must match the points `x`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients, `ans(j)` multiplies `T_j`
  END FUNCTION Chebyshev1Transform1
END INTERFACE Chebyshev1Transform

!----------------------------------------------------------------------------
!                                                     Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute modal coefficients from values at quadrature points.
!
! Computes the modal coefficients of the degree `n` expansion that
! matches the sampled values `coeff` at the quadrature points `x`.
! Entry `j` of `ans` is the coefficient of `T_j`.
!
! `coeff` holds function values at the points, not modal coefficients.
! Each coefficient is a weighted sum of `T_j(x) * coeff`, divided by the
! squared norm of `T_j`.
!
! If `quadType` is Gauss Lobatto and there are `n + 1` points, the
! last coefficient uses the norm `pi` instead.
!
! The number of points is `SIZE(coeff)`. The routine uses only the
! first `SIZE(coeff)` entries of `x` and `w`, so they can be longer.
!
! The routine writes only the first `tsize` entries of `ans`.
! The rest of `ans` stays unchanged.
!
! Changes:
! - 2026-12-09: an `x` longer than `coeff` is allowed. Before, it
!   wrote past the end of the work array.
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_1.F90)
! - [test 6](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_6.F90)
!   `x` and `w` longer than `coeff`
!
! See also: [[Chebyshev1Transform1]]

INTERFACE Chebyshev1Transform_
  MODULE PURE SUBROUTINE Chebyshev1Transform1_(n, coeff, x, w, &
                                               quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points
    REAL(DFP), INTENT(IN) :: x(0:)
    !! quadrature points, at least `SIZE(coeff)` entries
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, at least `SIZE(coeff)` entries
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`,
    !! it must match the points `x`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1Transform1_
END INTERFACE Chebyshev1Transform_

!----------------------------------------------------------------------------
!                                                     Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the polynomial basis.
!
! Computes the modal coefficients of the degree `n` expansion that
! matches the sampled values `coeff`. Entry `j` of `ans` is the
! coefficient of `T_j`.
!
! The caller supplies the polynomial values `PP`, so the routine does
! not evaluate the polynomials again. Use it when you transform many
! sets of values at the same points.
!
! `coeff` holds function values at the points, not modal coefficients.
! Each coefficient is a weighted sum of `PP * coeff`, divided by the
! squared norm of `T_j`.
!
! If `quadType` is Gauss Lobatto and there are `n + 1` points, the
! last coefficient uses the norm `pi` instead.
!
! The routine writes only the first `n + 1` entries of `ans`.
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_2.F90)
!   with `PP` from `Chebyshev1EvalAll_`
!
! See also: [[Chebyshev1Transform1_]]

INTERFACE Chebyshev1Transform_
  MODULE PURE SUBROUTINE Chebyshev1Transform4_(n, coeff, PP, w, &
                                               quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points
    REAL(DFP), INTENT(IN) :: PP(0:, 0:)
    !! polynomial values, `PP(i, j)` is `T_j` at point `i`,
    !! at least `SIZE(coeff)` rows and `n + 1` columns
    REAL(DFP), INTENT(IN) :: w(0:)
    !! quadrature weights, at least `SIZE(coeff)` entries
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`,
    !! it must match the points behind `PP`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1Transform4_
END INTERFACE Chebyshev1Transform_

!----------------------------------------------------------------------------
!                                                   Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the polynomial basis.
!
! Computes the modal coefficients of the function `f` on the interval
! from `x1` to `x2`. Entry `j` of `ans` is the coefficient of `T_j`.
!
! 1. Take `n + 1` quadrature points of type `quadType` on `[-1, 1]`.
! 2. Map the points to `[x1, x2]` and call `f` at each mapped point.
! 3. Transform the sampled values into modal coefficients.
!
! The coefficients belong to the reference coordinate in `[-1, 1]`.
!
! Returns:
!   ans : REAL(DFP) - modal coefficients, `n + 1` entries
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform_test_2.F90)
!
! See also: [[Chebyshev1Transform3_]]

INTERFACE Chebyshev1Transform
  MODULE FUNCTION Chebyshev1Transform3(n, f, quadType, x1, x2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable, the pointer must point to a function
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! end points of the interval
    REAL(DFP) :: ans(0:n)
    !! modal coefficients
  END FUNCTION Chebyshev1Transform3
END INTERFACE Chebyshev1Transform

!----------------------------------------------------------------------------
!                                                       Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the polynomial basis.
!
! Computes the modal coefficients of the function `f` on the interval
! from `x1` to `x2`. Entry `j` of `ans` is the coefficient of `T_j`.
!
! 1. Take `n + 1` quadrature points of type `quadType` on `[-1, 1]`.
! 2. Map the points to `[x1, x2]` and call `f` at each mapped point.
! 3. Transform the sampled values into modal coefficients.
!
! The coefficients belong to the reference coordinate in `[-1, 1]`.
! The routine writes `n + 1` entries of `ans` and returns the count in
! `tsize`.
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_2.F90)
!   with the callback form
!
! See also: [[Chebyshev1Transform3]]

INTERFACE Chebyshev1Transform_
  MODULE SUBROUTINE Chebyshev1Transform3_(n, f, quadType, x1, x2, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! function of one variable, the pointer must point to a function
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, for example `Gauss` or `GaussLobatto`
    REAL(DFP), INTENT(IN) :: x1, x2
    !! end points of the interval
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1Transform3_
END INTERFACE Chebyshev1Transform_

!----------------------------------------------------------------------------
!                                                         Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the polynomial basis.
!
! Computes the modal coefficients from function values at the standard
! Chebyshev quadrature points. Entry `j` of `ans` is the coefficient
! of `T_j`.
!
! The caller passes no points or weights. The routine uses cosine sums.
! The points are those of [[Chebyshev1Quadrature]]. They increase from
! -1 to +1.
!
! The routine accepts only `Gauss` and `GaussLobatto`. The number of
! points is `SIZE(coeff)`, and it must be at least `n + 1`.
! `GaussLobatto` needs at least two points.
! For any other `quadType`, the result is zero. The function is `PURE`,
! so it prints no error.
!
! `coeff` holds function values at the points, not modal coefficients.
!
! Changes:
! - 2026-12-09: both formulas use `SIZE(coeff)` points. Before, they
!   assumed `n + 1` points. Other values of `quadType` now give zero.
!   Before, they used the `Gauss` formula.
! - 2026-12-09: `ans(0)` is now set to zero before the `Gauss` sums.
! - 2026-12-09: the `GaussLobatto` sum no longer counts the last point
!   twice.
! - 2026-12-09: the odd coefficients have the right sign for the points
!   of [[Chebyshev1Quadrature]]. Before, the routine assumed decreasing
!   points and negated them.
!
! Returns:
!   ans : REAL(DFP) - modal coefficients, `ans(j)` multiplies `T_j`
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform_test_3.F90)
!
! See also: [[Chebyshev1Transform2_]]

INTERFACE Chebyshev1Transform
  MODULE PURE FUNCTION Chebyshev1Transform2(n, coeff, quadType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points, at least `n + 1`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, `Gauss` or `GaussLobatto`
    REAL(DFP) :: ans(0:n)
    !! modal coefficients
  END FUNCTION Chebyshev1Transform2
END INTERFACE Chebyshev1Transform

!----------------------------------------------------------------------------
!                                                       Chebyshev1Transform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the polynomial basis.
!
! Computes the modal coefficients from function values at the standard
! Chebyshev quadrature points. Entry `j` of `ans` is the coefficient
! of `T_j`.
!
! The caller passes no points or weights. The routine uses cosine sums.
! The points are those of [[Chebyshev1Quadrature]]. They increase from
! -1 to +1.
!
! The routine accepts only `Gauss` and `GaussLobatto`. The number of
! points is `SIZE(coeff)`, and it must be at least `n + 1`.
! `GaussLobatto` needs at least two points.
! For any other `quadType`, `ans(0:n)` is zero. The routine is `PURE`,
! so it prints no error.
!
! `coeff` holds function values at the points, not modal coefficients.
!
! The routine writes `ans(0:n)` and returns the count `n + 1` in
! `tsize`. It does not change the rest of `ans`.
!
! Changes:
! - 2026-12-09: both formulas use `SIZE(coeff)` points. Before, they
!   assumed `n + 1` points. Other values of `quadType` now give zero.
!   Before, they used the `Gauss` formula.
! - 2026-12-09: clears `ans(0:n)` before the sums. Before, it cleared
!   `ans(1:n+1)`, so `ans(0)` kept its old value and `ans(n+1)` was
!   written.
! - 2026-12-09: the `GaussLobatto` sum no longer counts the last point
!   twice.
! - 2026-12-09: the odd coefficients have the right sign for the points
!   of [[Chebyshev1Quadrature]]. Before, the routine assumed decreasing
!   points and negated them.
!
! Formula:
!   $$ans_j=\frac{1}{\|T_j\|^2}\sum_k w_k f_k T_j(x_k)$$
!
! Examples
!
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_3.F90)
! - [test 4](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_4.F90)
! - [test 5](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1Transform__test_5.F90)
!   more points than `n + 1`, `n = 0` and a Radau type
!
! See also: [[Chebyshev1Transform2]]

INTERFACE Chebyshev1Transform_
  MODULE PURE SUBROUTINE Chebyshev1Transform2_(n, coeff, quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! function values at the quadrature points, at least `n + 1`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type, `Gauss` or `GaussLobatto`
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! modal coefficients, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1Transform2_
END INTERFACE Chebyshev1Transform_

!----------------------------------------------------------------------------
!                                                 Chebyshev1InvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a polynomial expansion.
!
! Evaluates the expansion with modal coefficients `coeff` at the point
! `x`. This is the inverse of [[Chebyshev1Transform1]].
!
! Returns:
!   ans : REAL(DFP) - expansion value at `x`
!
! Formula:
!   $$y(x)=\sum_{j=0}^{n}c_j T_j(x)$$
!
! Examples
!
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1InvTransform_test_2.F90)
!
! See also: [[Chebyshev1InvTransform2]]

INTERFACE Chebyshev1InvTransform
  MODULE PURE FUNCTION Chebyshev1InvTransform1(n, coeff, x) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! expansion value at the point
  END FUNCTION Chebyshev1InvTransform1
END INTERFACE Chebyshev1InvTransform

!----------------------------------------------------------------------------
!                                                 Chebyshev1InvTransform
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate a polynomial expansion.
!
! Evaluates the expansion with modal coefficients `coeff` at each point
! of `x`. The result holds one value per point.
!
! Returns:
!   ans : REAL(DFP) - expansion values, `SIZE(ans) = SIZE(x)`
!
! Formula:
!   $$y(x)=\sum_{j=0}^{n}c_j T_j(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1InvTransform_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1InvTransform_test_2.F90)
!   with round trips through `Chebyshev1Transform`
!
! See also: [[Chebyshev1InvTransform1]]

INTERFACE Chebyshev1InvTransform
  MODULE PURE FUNCTION Chebyshev1InvTransform2(n, coeff, x) &
        & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
    !! modal coefficients, `coeff(j)` multiplies `T_j`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! expansion values at the points
  END FUNCTION Chebyshev1InvTransform2
END INTERFACE Chebyshev1InvTransform

!----------------------------------------------------------------------------
!                                               Chebyshev1GradientCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Differentiate modal coefficients in the same family.
!
! Takes the modal coefficients of a polynomial and returns the modal
! coefficients of its first derivative.
! Both use the same basis `T_0` to `T_n`.
! The last entry of the result is zero, because the derivative has
! degree `n - 1`.
!
! Changes:
! - 2026-12-09: for `n = 1` the result is the full derivative. Before,
!   `ans(0)` was halved twice.
!
! Returns:
!   ans : REAL(DFP) - derivative coefficients, `ans(j)` multiplies `T_j`
!
! Formula:
!   $$\sum_{j=0}^{n}d_j T_j(x)=\sum_{j=0}^{n}c_j T_j'(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientCoeff_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientCoeff_test_2.F90)
!   with `n = 0`, `n = 1` and `n = 5`
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1GradientCoeff_test_3.F90)
!   with `n = 1` and `n = 2`
!
! See also: [[Chebyshev1Transform1]]

INTERFACE Chebyshev1GradientCoeff
  MODULE PURE FUNCTION Chebyshev1GradientCoeff1(n, coeff) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
      !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: coeff(0:n)
      !! modal coefficients, for example from `Chebyshev1Transform`
    REAL(DFP) :: ans(0:n)
      !! modal coefficients of the derivative
  END FUNCTION Chebyshev1GradientCoeff1
END INTERFACE Chebyshev1GradientCoeff

!----------------------------------------------------------------------------
!                                                           Chebyshev1DMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the nodal first derivative matrix.
!
! Returns the matrix `D` that differentiates a polynomial of degree `n`
! given by its values at the `n + 1` quadrature points `x`.
! Multiplying `D` by the nodal values gives the nodal derivative values.
!
! Pass the points in the order the quadrature routine returns them.
! The routine accepts only `Gauss` and `GaussLobatto`.
! For any other `quadType`, it returns a zero matrix. The function is
! `PURE`, so it prints no error.
!
! For `n = 0` there is one point, so the result is the zero matrix.
!
! Changes:
! - 2026-12-09: an unsupported `quadType` gives a zero matrix. Before,
!   `ans` was left undefined.
! - 2026-12-09: `GaussLobatto` with `n = 0` gives zero. Before, it
!   divided by zero.
!
! Returns:
!   ans : REAL(DFP) - derivative matrix, `n + 1` rows and columns
!
! Formula:
!   $$f'(x_i)=\sum_{j=0}^{n}D_{ij} f(x_j)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1DMatrix_test_1.F90)
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1DMatrix_test_2.F90)
!   with Gauss and Gauss Lobatto points
! - [test 3](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1DMatrix_test_3.F90)
!   unsupported `quadType`
! - [test 4](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1DMatrix_test_4.F90)
!   `GaussLobatto` with one point
!
! See also: [[Chebyshev1DMatEvenOdd1]]

INTERFACE Chebyshev1DMatrix
  MODULE PURE FUNCTION Chebyshev1DMatrix1(n, x, quadType) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
      !! interpolation degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(0:n)
      !! quadrature points, `n + 1` entries
    INTEGER(I4B), INTENT(IN) :: quadType
      !! quadrature type, `Gauss` or `GaussLobatto`,
      !! it must match the points `x`
    REAL(DFP) :: ans(0:n, 0:n)
      !! derivative matrix, `ans(i, j)` is `D_ij`
  END FUNCTION Chebyshev1DMatrix1
END INTERFACE Chebyshev1DMatrix

!----------------------------------------------------------------------------
!                                                 Chebyshev1DMatEvenOdd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Split a derivative matrix into even and odd blocks.
!
! Combines each column of `D` with its mirror column `n - j`.
! The sum gives the even block `e`.
! The difference gives the odd block `o`.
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
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1DMatEvenOdd_test_1.F90)
!
! See also: [[Chebyshev1DMatrix1]]

INTERFACE Chebyshev1DMatEvenOdd
  MODULE PURE SUBROUTINE Chebyshev1DMatEvenOdd1(n, D, e, o)
    INTEGER(I4B), INTENT(IN) :: n
      !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: D(0:n, 0:n)
      !! nodal derivative matrix, `n + 1` rows and columns
    REAL(DFP), INTENT(OUT) :: e(0:, 0:)
      !! even block, see the Description for its shape
    REAL(DFP), INTENT(OUT) :: o(0:, 0:)
      !! odd block, see the Description for its shape
  END SUBROUTINE Chebyshev1DMatEvenOdd1
END INTERFACE Chebyshev1DMatEvenOdd

!----------------------------------------------------------------------------
!                                                 Chebyshev1LaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return second derivatives through degree n at one point.
!
! Returns the second derivatives of `T_0` to `T_n` at the point `x`.
! Entry `j + 1` of the result is the second derivative of `T_j`.
!
! The routine differentiates the three-term recurrence twice.
! The second derivatives of `T_0` and `T_1` are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, `n + 1` entries
!
! Formula:
!   $$ans_{j+1}=T_j''(x), \quad j=0,\ldots,n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll_test_1.F90)
!   finite difference of the first derivative
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll_test_2.F90)
!   analytic second derivatives
!
! See also: [[Chebyshev1LaplacianEvalAll1_]]

INTERFACE Chebyshev1LaplacianEvalAll
  MODULE PURE FUNCTION Chebyshev1LaplacianEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! second derivatives of `T_0` to `T_n` at `x`
  END FUNCTION Chebyshev1LaplacianEvalAll1
END INTERFACE Chebyshev1LaplacianEvalAll

!----------------------------------------------------------------------------
!                                                 Chebyshev1LaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute second derivatives through degree n at one point.
!
! Writes the second derivatives of `T_0` to `T_n` at the point `x` into
! `ans`. Entry `j + 1` is the second derivative of `T_j`.
! The routine writes `n + 1` entries and returns the count in `tsize`.
! It does not touch the other entries of `ans`.
!
! The routine differentiates the three-term recurrence twice.
! The second derivatives of `T_0` and `T_1` are zero.
! If `n < 0`, `tsize` is 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ans_{j+1}=T_j''(x), \quad j=0,\ldots,n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll__test_1.F90)
!   finite difference of the first derivative
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll__test_2.F90)
!   analytic second derivatives
!
! See also: [[Chebyshev1LaplacianEvalAll1]]

INTERFACE Chebyshev1LaplacianEvalAll_
  MODULE PURE SUBROUTINE Chebyshev1LaplacianEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! second derivatives, needs at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, equal to `n + 1`
  END SUBROUTINE Chebyshev1LaplacianEvalAll1_
END INTERFACE Chebyshev1LaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                 Chebyshev1LaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return second derivatives through degree n at several points.
!
! Returns the second derivatives of `T_0` to `T_n` at every point of `x`.
! Row `i` belongs to the point `x(i)`.
! Column `j + 1` belongs to the polynomial `T_j`.
!
! The routine differentiates the three-term recurrence twice.
! The second derivatives of `T_0` and `T_1` are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$ans_{i,j+1}=T_j''(x_i), \quad j=0,\ldots,n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll_test_1.F90)
!   finite difference of the first derivative
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll_test_2.F90)
!   analytic second derivatives
!
! See also: [[Chebyshev1LaplacianEvalAll2_]]

INTERFACE Chebyshev1LaplacianEvalAll
  MODULE PURE FUNCTION Chebyshev1LaplacianEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! second derivatives of `T_0` to `T_n` at the points
  END FUNCTION Chebyshev1LaplacianEvalAll2
END INTERFACE Chebyshev1LaplacianEvalAll

!----------------------------------------------------------------------------
!                                                Chebyshev1LaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Compute second derivatives through degree n at several points.
!
! Writes the second derivatives of `T_0` to `T_n` at every point of `x`
! into `ans`. Row `i` belongs to the point `x(i)`.
! Column `j + 1` belongs to the polynomial `T_j`.
! The routine returns the size of the block it wrote in `nrow` and
! `ncol`. It does not touch the other entries of `ans`.
!
! The routine differentiates the three-term recurrence twice.
! The second derivatives of `T_0` and `T_1` are zero.
! If `n < 0`, `nrow` and `ncol` are 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ans_{i,j+1}=T_j''(x_i), \quad j=0,\ldots,n$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll__test_1.F90)
!   finite difference of the first derivative
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEvalAll__test_2.F90)
!   analytic second derivatives
!
! See also: [[Chebyshev1LaplacianEvalAll2]]

INTERFACE Chebyshev1LaplacianEvalAll_
  MODULE PURE SUBROUTINE Chebyshev1LaplacianEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! second derivatives, needs at least `SIZE(x)` rows and `n + 1`
    !! columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, equal to `SIZE(x)`, and number of
    !! columns written, equal to `n + 1`
  END SUBROUTINE Chebyshev1LaplacianEvalAll2_
END INTERFACE Chebyshev1LaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                    Chebyshev1LaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the second derivative of `T_n` at one point.
!
! Returns the second derivative of the Chebyshev polynomial `T_n` at
! the point `x`.
!
! The routine differentiates the three-term recurrence twice.
! The second derivatives of `T_0` and `T_1` are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivative of `T_n` at `x`
!
! Formula:
!   $$ans=T_n''(x)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEval_test_1.F90)
!   finite difference of the first derivative
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEval_test_2.F90)
!   analytic second derivatives
!
! See also: [[Chebyshev1LaplacianEval2]]

INTERFACE Chebyshev1LaplacianEval
  MODULE PURE FUNCTION Chebyshev1LaplacianEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! second derivative of `T_n` at `x`
  END FUNCTION Chebyshev1LaplacianEval1
END INTERFACE Chebyshev1LaplacianEval

!----------------------------------------------------------------------------
!                                                     Chebyshev1LaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the second derivative of `T_n` at several points.
!
! Returns the second derivative of the Chebyshev polynomial `T_n` at
! every point of `x`. Entry `i` of the result belongs to `x(i)`.
!
! The routine differentiates the three-term recurrence twice.
! The second derivatives of `T_0` and `T_1` are zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, `SIZE(x)` entries
!
! Formula:
!   $$ans_i=T_n''(x_i)$$
!
! Examples
!
! - [test 1](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEval_test_1.F90)
!   finite difference of the first derivative
! - [test 2](|base|Chebyshev1PolynomialUtility/examples/Chebyshev1LaplacianEval_test_2.F90)
!   analytic second derivatives
!
! See also: [[Chebyshev1LaplacianEval1]]

INTERFACE Chebyshev1LaplacianEval
  MODULE PURE FUNCTION Chebyshev1LaplacianEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! second derivatives of `T_n` at the points
  END FUNCTION Chebyshev1LaplacianEval2
END INTERFACE Chebyshev1LaplacianEval

END MODULE Chebyshev1PolynomialUtility

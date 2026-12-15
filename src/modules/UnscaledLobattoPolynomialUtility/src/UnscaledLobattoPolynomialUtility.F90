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
! summary: Unscaled integrated Legendre basis utilities.
!
! This module provides the unscaled Lobatto basis on the interval
! `[-1, 1]`. It evaluates the basis and builds its zeros, monomial
! expansions, gradients, mass matrix and stiffness matrix.
!
! The first two modes are the endpoint functions. The other modes vanish
! at both endpoints. Their derivatives are Legendre polynomials.
!
! Unlike the scaled Lobatto interior modes, the derivative norms of these
! modes are not one.
!
! Formula:
! $$\psi_0=(1-x)/2,\quad\psi_1=(1+x)/2$$
! $$\psi_n=(P_n-P_{n-2})/(2n-1),\quad n\ge2$$

MODULE UnscaledLobattoPolynomialUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
PUBLIC :: UnscaledLobattoLeadingCoeff
PUBLIC :: UnscaledLobattoZeros
PUBLIC :: UnscaledLobattoEval
PUBLIC :: UnscaledLobattoEvalAll
PUBLIC :: UnscaledLobattoEvalAll_
PUBLIC :: UnscaledLobattoMonomialExpansionAll
PUBLIC :: UnscaledLobattoMonomialExpansion
PUBLIC :: UnscaledLobattoGradientEvalAll
PUBLIC :: UnscaledLobattoGradientEvalAll_
PUBLIC :: UnscaledLobattoGradientEval
PUBLIC :: UnscaledLobattoLaplacianEvalAll
PUBLIC :: UnscaledLobattoLaplacianEvalAll_
PUBLIC :: UnscaledLobattoLaplacianEval
PUBLIC :: UnscaledLobattoMassMatrix
PUBLIC :: UnscaledLobattoNormSQR
PUBLIC :: UnscaledLobattoStiffnessMatrix

!----------------------------------------------------------------------------
!                                               UnscaledLobattoLeadingCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficient of the highest power.
!
! Returns the leading coefficient of the polynomial of degree `n`.
! For `n >= 2`, it is the Legendre leading coefficient divided by
! `2n - 1`.
!
! @note
! The endpoint functions are $(1-x)/2$ for `n = 0` and $(1+x)/2$ for
! `n = 1`. The function returns `-0.5` for `n = 0` and `0.5` for `n = 1`.
! @endnote
!
! @warning
! With 32-bit integers the result is wrong for `n >= 7`. The factorial of
! `2n` does not fit in the integer kind.
! @endwarning
!
! Changes:
! - 2026-12-09: the signs for `n = 0` and `n = 1` are swapped. Before,
!   `n = 0` gave `0.5` and `n = 1` gave `-0.5`.
!
! Returns:
!   ans : REAL(DFP) - coefficient of `x^n`
!
! Formula:
! $$p_n(x)=k_n x^n+\cdots$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLeadingCoeff_test_1.F90)
!   with `n=2`
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLeadingCoeff_test_2.F90)
!   endpoint functions, `n = 0` and `n = 1`

INTERFACE
  MODULE PURE FUNCTION UnscaledLobattoLeadingCoeff(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! coefficient of the highest power
  END FUNCTION UnscaledLobattoLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-08
! summary: Square norm of UnscaledLobatto polynomial
!
! Returns the integral of the square of the polynomial of degree `n`
! over `[-1, 1]`.
!
! For `n=0` and `n=1`, the value is `2/3`.
! For `n >= 2`, the value is `4 / ((2n-3)(2n-1)(2n+1))`.
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoNormSQR_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION UnscaledLobattoNormSQR(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans
    !! square of the norm
  END FUNCTION UnscaledLobattoNormSQR
END INTERFACE

!----------------------------------------------------------------------------
!                                                       UnscaledLobattoZeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the zeros of an unscaled Lobatto polynomial.
!
! Returns the `n` zeros of the polynomial of degree `n`, in increasing
! order. They are also the `n` Gauss-Lobatto points on `[-1, 1]`.
!
! - For `n < 1` the result is an empty array.
! - For `n = 1` the zero is `-1`. The polynomial is $(1+x)/2$.
! - For `n >= 2` the first zero is `-1` and the last zero is `1`.
!   The interior zeros are the roots of the Jacobi polynomial with
!   `alpha=1` and `beta=1` of degree `n-2`.
!
! Changes:
! - 2026-12-09: for `n = 1` the result is `-1`. Before, it was `1`, which
!   is not a zero of $(1+x)/2$.
!
! Returns:
!   ans : REAL(DFP) - nodes, size `n`
!
! Formula:
! $$z_1=-1,\quad z_n=1,\quad P_{n-2}^{(1,1)}(z_i)=0$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoZeros_test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoZeros_test_2.F90)
!   with several values of `n`
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoZeros_test_3.F90)
!   with `n = 1` and `n = 0`

INTERFACE
  MODULE FUNCTION UnscaledLobattoZeros(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, also the number of zeros
    REAL(DFP) :: ans(n)
    !! zeros in increasing order
  END FUNCTION UnscaledLobattoZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                        UnscaledLobattoEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one polynomial.
!
! Returns the value of the polynomial of degree `n` at the point `x`.
!
! Formula:
! $$y=p_n(x)$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEval_test_1.F90)
!   compares scalar and vector calls
!
! See also: [[UnscaledLobattoEval2]]

INTERFACE UnscaledLobattoEval
  MODULE PURE FUNCTION UnscaledLobattoEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! value of the polynomial at `x`
  END FUNCTION UnscaledLobattoEval1
END INTERFACE UnscaledLobattoEval

!----------------------------------------------------------------------------
!                                                          UnscaledLobattoEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one polynomial.
!
! Returns the values of the polynomial of degree `n` at all points
! in `x`.
!
! Formula:
! $$y_i=p_n(x_i)$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEval_test_1.F90)
!   compares scalar and vector calls
!
! See also: [[UnscaledLobattoEval1]]

INTERFACE UnscaledLobattoEval
  MODULE PURE FUNCTION UnscaledLobattoEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x))
    !! value of the polynomial at each point of `x`
  END FUNCTION UnscaledLobattoEval2
END INTERFACE UnscaledLobattoEval

!----------------------------------------------------------------------------
!                                                    UnscaledLobattoEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Evaluates the polynomials of degree 0 to `n` at the point `x`.
! Entry `j+1` of the result holds the polynomial of degree `j`.
!
! Formula:
! $$y_{j+1}=p_j(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll_test_2.F90)
!
! See also: [[UnscaledLobattoEvalAll1_]]

INTERFACE UnscaledLobattoEvalAll
  MODULE PURE FUNCTION UnscaledLobattoEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(n + 1)
    !! values of the polynomials of degree 0 to `n` at `x`
  END FUNCTION UnscaledLobattoEvalAll1
END INTERFACE UnscaledLobattoEvalAll

!----------------------------------------------------------------------------
!                                                   UnscaledLobattoEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Evaluates the polynomials of degree 0 to `n` at the point `x`.
! It writes the values into the preallocated array `ans`.
!
! The routine sets `tsize` to `n + 1`. Only `ans(1:tsize)` holds the
! result. Entry `j+1` holds the polynomial of degree `j`.
! If `n < 0`, `tsize` is 0 and `ans` is not changed.
!
! @note
! `ans` must have at least `n + 1` entries.
! @endnote
!
! Changes:
! - 2026-12-09: `n < 0` returns `tsize = 0`. Before, it wrote outside the
!   active part of `ans`.
!
! Formula:
! $$y_{j+1}=p_j(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_3.F90)
!   `n < 0`
!
! See also: [[UnscaledLobattoEvalAll1]]

INTERFACE UnscaledLobattoEvalAll_
  MODULE PURE SUBROUTINE UnscaledLobattoEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values of the polynomials of degree 0 to `n` at `x`,
    !! size at least `n + 1`; active part is `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`, equal to `n + 1`
  END SUBROUTINE UnscaledLobattoEvalAll1_
END INTERFACE UnscaledLobattoEvalAll_

!----------------------------------------------------------------------------
!                                                     UnscaledLobattoEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Evaluates the polynomials of degree 0 to `n` at all points in `x`.
! Each row of the result belongs to one point.
! Column `j+1` holds the polynomial of degree `j`.
!
! Formula:
! $$Y_{i,j+1}=p_j(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll_test_1.F90)
!
! See also: [[UnscaledLobattoEvalAll2_]]

INTERFACE UnscaledLobattoEvalAll

  MODULE PURE FUNCTION UnscaledLobattoEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! values of the polynomials; row `i` is point `x(i)`, column `j+1`
    !! is the polynomial of degree `j`
  END FUNCTION UnscaledLobattoEvalAll2
END INTERFACE UnscaledLobattoEvalAll

!----------------------------------------------------------------------------
!                                                 UnscaledLobattoEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate polynomials through degree n.
!
! Evaluates the polynomials of degree 0 to `n` at all points in `x`.
! It writes the values into the preallocated array `ans`.
!
! The routine sets `nrow` to `SIZE(x)` and `ncol` to `n + 1`.
! Only `ans(1:nrow, 1:ncol)` holds the result.
! Row `i` belongs to the point `x(i)`.
! Column `j+1` holds the polynomial of degree `j`.
! If `n < 0`, `nrow` and `ncol` are 0 and `ans` is not changed.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! @endnote
!
! Changes:
! - 2026-12-09: `n < 0` returns `nrow = ncol = 0`. Before, it wrote
!   outside the active part of `ans`.
!
! Formula:
! $$Y_{i,j+1}=p_j(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_3.F90)
!   `n < 0`
!
! See also: [[UnscaledLobattoEvalAll2]]

INTERFACE UnscaledLobattoEvalAll_

  MODULE PURE SUBROUTINE UnscaledLobattoEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values of the polynomials, size at least `SIZE(x)` by `n + 1`;
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, equal to `SIZE(x)`
    !! `ncol` is the number of columns written, equal to `n + 1`
  END SUBROUTINE UnscaledLobattoEvalAll2_
END INTERFACE UnscaledLobattoEvalAll_

!----------------------------------------------------------------------------
!                                       UnscaledLobattoMonomialExpansionAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Expand all polynomials through degree n in monomials.
!
! Returns the monomial coefficients of the polynomials of degree 0 to `n`.
! The result has `MAX(n, 1) + 1` rows and `n + 1` columns.
! Row `k+1` holds the coefficient of `x**k`.
! Column `j+1` belongs to the polynomial of degree `j`.
! The first two columns hold the two endpoint functions.
! Both endpoint functions are linear.
!
! For `n >= 1` the matrix is square. For `n = 0` it has two rows, so it
! holds both terms of the polynomial $(1-x)/2$. For `n < 0` it has no
! columns.
!
! Changes:
! - 2026-12-09: for `n = 0` the result has two rows, `1/2` and `-1/2`.
!   Before, it had one row and lost the `x` term.
! - 2026-12-09: `n < 0` returns the empty result. Before, it wrote into
!   a result with no columns.
!
! Returns:
!   ans : REAL(DFP)(MAX(n, 1) + 1, n + 1) - coefficients, one column per
!   polynomial
!
! Formula:
! $$p_j(x)=\sum_{k=0}^{\max(n,1)} C_{k+1,j+1}x^k$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMonomialExpansionAll_test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMonomialExpansionAll_test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMonomialExpansionAll_test_3.F90)
!   `n = 0` and agreement with [[UnscaledLobattoEvalAll]]
!
! See also: [[UnscaledLobattoMonomialExpansion]]

INTERFACE
  MODULE PURE FUNCTION UnscaledLobattoMonomialExpansionAll(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP) :: ans(1:MAX(n, 1) + 1, 1:n + 1)
    !! coefficients; row `k+1` is the power `k`, column `j+1` is
    !! the polynomial of degree `j`
  END FUNCTION UnscaledLobattoMonomialExpansionAll
END INTERFACE

!----------------------------------------------------------------------------
!                                           UnscaledLobattoMonomialExpansion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Expand one polynomial in monomials.
!
! Returns the monomial coefficients of the polynomial of degree `n`.
! Entry `k+1` of the result is the coefficient of `x**k`.
! The result has `MAX(n, 1) + 1` entries.
!
! For `n = 0` the polynomial $(1-x)/2$ is linear, so the result is
! `[1/2, -1/2]`. For `n < 0` the result is `[0, 0]`.
!
! Changes:
! - 2026-12-09: for `n = 0` the result has two entries. Before, it had
!   one entry and lost the `x` term.
! - 2026-12-09: `n < 0` returns zeros. Before, it read a column outside
!   the expansion matrix.
!
! Returns:
!   ans : REAL(DFP)(MAX(n, 1) + 1) - coefficients, `ans(k+1)` multiplies
!   `x**k`
!
! Formula:
! $$p_n(x)=\sum_{k=0}^{\max(n,1)} c_{k+1}x^k$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMonomialExpansion_test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMonomialExpansion_test_2.F90)
!   `n = 0` and agreement with [[UnscaledLobattoEval]]
!
! See also: [[UnscaledLobattoMonomialExpansionAll]]

INTERFACE
  MODULE PURE FUNCTION UnscaledLobattoMonomialExpansion(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP) :: ans(1:MAX(n, 1) + 1)
    !! coefficients in increasing power of `x`
  END FUNCTION UnscaledLobattoMonomialExpansion
END INTERFACE

!----------------------------------------------------------------------------
!                                           UnscaledLobattoGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Evaluates the first derivatives of the polynomials of degree 0 to `n`
! at the point `x`.
! Entry `j+1` of the result is the derivative of the polynomial of
! degree `j`.
!
! Formula:
! $$y_{j+1}=p_j'(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEvalAll_test_2.F90)
!
! See also: [[UnscaledLobattoGradientEvalAll1_]]

INTERFACE UnscaledLobattoGradientEvalAll
  MODULE PURE FUNCTION UnscaledLobattoGradientEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! derivative values, entry `j+1` is the degree `j`
  END FUNCTION UnscaledLobattoGradientEvalAll1
END INTERFACE UnscaledLobattoGradientEvalAll

!----------------------------------------------------------------------------
!                                          UnscaledLobattoGradientEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Evaluates the first derivatives of the polynomials of degree 0 to `n`
! at the point `x`.
! It writes the values into the preallocated array `ans`.
!
! The routine sets `tsize` to `n + 1`. Only `ans(1:tsize)` holds the
! result. Entry `j+1` holds the derivative of the polynomial of degree `j`.
! If `n < 0`, `tsize` is 0 and `ans` is not changed.
!
! @note
! `ans` must have at least `n + 1` entries.
! @endnote
!
! Changes:
! - 2026-12-09: `n < 0` returns `tsize = 0`. Before, it wrote outside the
!   active part of `ans`.
!
! Formula:
! $$y_{j+1}=p_j'(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEvalAll__test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_3.F90)
!   `n < 0`
!
! See also: [[UnscaledLobattoGradientEvalAll1]]

INTERFACE UnscaledLobattoGradientEvalAll_
  MODULE PURE SUBROUTINE UnscaledLobattoGradientEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! derivative values at `x`, size at least `n + 1`;
    !! active part is `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `ans`, equal to `n + 1`
  END SUBROUTINE UnscaledLobattoGradientEvalAll1_
END INTERFACE UnscaledLobattoGradientEvalAll_

!----------------------------------------------------------------------------
!                                           UnscaledLobattoGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Evaluates the first derivatives of the polynomials of degree 0 to `n`
! at all points in `x`.
! Each row of the result belongs to one point.
! Column `j+1` holds the derivative of the polynomial of degree `j`.
!
! Formula:
! $$Y_{i,j+1}=p_j'(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEvalAll_test_1.F90)
!
! See also: [[UnscaledLobattoGradientEvalAll2_]]

INTERFACE UnscaledLobattoGradientEvalAll
  MODULE PURE FUNCTION UnscaledLobattoGradientEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! derivative values; row `i` is point `x(i)`, column `j+1`
    !! is the derivative of the polynomial of degree `j`
  END FUNCTION UnscaledLobattoGradientEvalAll2
END INTERFACE UnscaledLobattoGradientEvalAll

!----------------------------------------------------------------------------
!                                          UnscaledLobattoGradientEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives through degree n.
!
! Evaluates the first derivatives of the polynomials of degree 0 to `n`
! at all points in `x`.
! It writes the values into the preallocated array `ans`.
!
! The routine sets `nrow` to `SIZE(x)` and `ncol` to `n + 1`.
! Only `ans(1:nrow, 1:ncol)` holds the result.
! Row `i` belongs to the point `x(i)`.
! Column `j+1` holds the derivative of the polynomial of degree `j`.
! If `n < 0`, `nrow` and `ncol` are 0 and `ans` is not changed.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! @endnote
!
! Changes:
! - 2026-12-09: `n < 0` returns `nrow = ncol = 0`. Before, it wrote
!   outside the active part of `ans`.
!
! Formula:
! $$Y_{i,j+1}=p_j'(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEvalAll__test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEvalAll__test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_3.F90)
!   `n < 0`
!
! See also: [[UnscaledLobattoGradientEvalAll2]]

INTERFACE UnscaledLobattoGradientEvalAll_
  MODULE PURE SUBROUTINE UnscaledLobattoGradientEvalAll2_(n, x, ans, &
                                                          nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! derivative values, size at least `SIZE(x)` by `n + 1`;
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, equal to `SIZE(x)`
    !! `ncol` is the number of columns written, equal to `n + 1`
  END SUBROUTINE UnscaledLobattoGradientEvalAll2_
END INTERFACE UnscaledLobattoGradientEvalAll_

!----------------------------------------------------------------------------
!                                                  UnscaledLobattoGradientEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative.
!
! Evaluates the first derivative of the polynomial of degree `n`
! at the point `x`.
! For `n = 0` the derivative is `-0.5`, and for `n = 1` it is `0.5`.
! For `n >= 2` it is the Legendre polynomial of degree `n - 1`.
!
! Formula:
! $$y=p_n'(x)$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEval_test_1.F90)
!
! See also: [[UnscaledLobattoGradientEval2]]

INTERFACE UnscaledLobattoGradientEval
  MODULE PURE FUNCTION UnscaledLobattoGradientEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! derivative value at `x`
  END FUNCTION UnscaledLobattoGradientEval1
END INTERFACE UnscaledLobattoGradientEval

!----------------------------------------------------------------------------
!                                                  UnscaledLobattoGradientEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative.
!
! Evaluates the first derivative of the polynomial of degree `n`
! at all points in `x`.
! Entry `i` of the result belongs to the point `x(i)`.
! For `n = 0` the derivative is `-0.5`, and for `n = 1` it is `0.5`.
! For `n >= 2` it is the Legendre polynomial of degree `n - 1`.
!
! Formula:
! $$y_i=p_n'(x_i)$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoGradientEval_test_1.F90)
!
! See also: [[UnscaledLobattoGradientEval1]]

INTERFACE UnscaledLobattoGradientEval
  MODULE PURE FUNCTION UnscaledLobattoGradientEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! degree of the polynomial, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! derivative values, `ans(i)` is the value at `x(i)`
  END FUNCTION UnscaledLobattoGradientEval2
END INTERFACE UnscaledLobattoGradientEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the mass matrix on the biunit interval.
!
! Returns the mass matrix of the unscaled Lobatto polynomials
! of degree 0 to `n`.
! Row and column `j+1` belong to the polynomial of degree `j`.
! The matrix is symmetric.
! For `n < 0` the result is an empty matrix.
!
! Changes:
! - 2026-12-09: `n < 0` returns the empty matrix. Before, it wrote into
!   the empty result.
!
! Formula:
! $$M_{ij}=\int_{-1}^{1}p_i(x)p_j(x)\,dx$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMassMatrix_test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoMassMatrix_test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_3.F90)
!   `n < 0`
!
! See also: [[UnscaledLobattoStiffnessMatrix]]

INTERFACE
  MODULE PURE FUNCTION UnscaledLobattoMassMatrix(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP) :: ans(n + 1, n + 1)
    !! mass matrix, row and column `j+1` is the degree `j`
  END FUNCTION UnscaledLobattoMassMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the stiffness matrix on the biunit interval.
!
! Returns the stiffness matrix of the unscaled Lobatto polynomials
! of degree 0 to `n`.
! Row and column `j+1` belong to the polynomial of degree `j`.
! The matrix is symmetric.
! For `n < 0` the result is an empty matrix.
!
! Changes:
! - 2026-12-09: `n < 0` returns the empty matrix. Before, it wrote into
!   the empty result.
!
! Formula:
! $$K_{ij}=\int_{-1}^{1}p_i'(x)p_j'(x)\,dx$$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoStiffnessMatrix_test_1.F90)
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoStiffnessMatrix_test_2.F90)
! - [test 3](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoEvalAll__test_3.F90)
!   `n < 0`
!
! See also: [[UnscaledLobattoMassMatrix]]

INTERFACE
  MODULE PURE FUNCTION UnscaledLobattoStiffnessMatrix(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP) :: ans(n + 1, n + 1)
    !! stiffness matrix, row and column `j+1` is the degree `j`
  END FUNCTION UnscaledLobattoStiffnessMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                            UnscaledLobattoLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of unscaled Lobatto polynomials.
!
! Computes the second derivatives of the polynomials of degree 0 to `n`
! at the point `x`. Entry `k + 1` belongs to degree `k`.
!
! The second derivative of degree 0 and 1 is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, `n + 1` values
!
! Formula:
!   $$ \phi_k'' = P_{k-1}', \quad k \ge 2 $$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll_test_2.F90)
!
! See also: [[UnscaledLobattoLaplacianEvalAll1_]]

INTERFACE UnscaledLobattoLaplacianEvalAll
  MODULE PURE FUNCTION UnscaledLobattoLaplacianEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans(1:n + 1)
    !! second derivatives, one entry per degree 0 to `n`
  END FUNCTION UnscaledLobattoLaplacianEvalAll1
END INTERFACE UnscaledLobattoLaplacianEvalAll

!----------------------------------------------------------------------------
!                                          UnscaledLobattoLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of unscaled Lobatto polynomials.
!
! Computes the second derivatives of the polynomials of degree 0 to `n`
! at the point `x`. Entry `k + 1` belongs to degree `k`.
!
! It writes `ans(1:tsize)` and does not change the rest of `ans`.
! The second derivative of degree 0 and 1 is zero.
! If `n < 0`, `tsize` is 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ \phi_k'' = P_{k-1}', \quad k \ge 2 $$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll__test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll__test_2.F90)
!
! See also: [[UnscaledLobattoLaplacianEvalAll1]]

INTERFACE UnscaledLobattoLaplacianEvalAll_
  MODULE PURE SUBROUTINE UnscaledLobattoLaplacianEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! second derivatives, at least `n + 1` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `n + 1`
  END SUBROUTINE UnscaledLobattoLaplacianEvalAll1_
END INTERFACE UnscaledLobattoLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                            UnscaledLobattoLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of unscaled Lobatto polynomials.
!
! Computes the second derivatives of the polynomials of degree 0 to `n`
! at each point of `x`. Row `i` belongs to `x(i)`.
! Column `k + 1` belongs to degree `k`.
!
! The second derivative of degree 0 and 1 is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, shape `SIZE(x)` by `n + 1`
!
! Formula:
!   $$ \phi_k'' = P_{k-1}', \quad k \ge 2 $$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll_test_2.F90)
!
! See also: [[UnscaledLobattoLaplacianEvalAll2_]]

INTERFACE UnscaledLobattoLaplacianEvalAll
  MODULE PURE FUNCTION UnscaledLobattoLaplacianEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! second derivatives, one row per point, one column per degree
  END FUNCTION UnscaledLobattoLaplacianEvalAll2
END INTERFACE UnscaledLobattoLaplacianEvalAll

!----------------------------------------------------------------------------
!                                           UnscaledLobattoLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of unscaled Lobatto polynomials.
!
! Computes the second derivatives of the polynomials of degree 0 to `n`
! at each point of `x`. Row `i` belongs to `x(i)`.
! Column `k + 1` belongs to degree `k`.
!
! It writes `ans(1:nrow, 1:ncol)` and does not change the rest of `ans`.
! The second derivative of degree 0 and 1 is zero.
! If `n < 0`, `nrow` and `ncol` are 0.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ \phi_k'' = P_{k-1}', \quad k \ge 2 $$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll__test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEvalAll__test_2.F90)
!
! See also: [[UnscaledLobattoLaplacianEvalAll2]]

INTERFACE UnscaledLobattoLaplacianEvalAll_
  MODULE PURE SUBROUTINE UnscaledLobattoLaplacianEvalAll2_(n, x, ans, &
                                                           nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! second derivatives, at least `SIZE(x)` rows and `n + 1` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows, `SIZE(x)`, and columns, `n + 1`, written
  END SUBROUTINE UnscaledLobattoLaplacianEvalAll2_
END INTERFACE UnscaledLobattoLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                               UnscaledLobattoLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of unscaled Lobatto polynomials.
!
! Computes the second derivative of the degree `n` polynomial at the
! point `x`.
!
! The second derivative of degree 0 and 1 is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivative at `x`
!
! Formula:
!   $$ \phi_k'' = P_{k-1}', \quad k \ge 2 $$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEval_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEval_test_2.F90)

INTERFACE UnscaledLobattoLaplacianEval
  MODULE PURE FUNCTION UnscaledLobattoLaplacianEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x
    !! evaluation point
    REAL(DFP) :: ans
    !! second derivative at `x`
  END FUNCTION UnscaledLobattoLaplacianEval1
END INTERFACE UnscaledLobattoLaplacianEval
!!

!----------------------------------------------------------------------------
!                                               UnscaledLobattoLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of unscaled Lobatto polynomials.
!
! Computes the second derivative of the degree `n` polynomial at each
! point of `x`.
!
! The second derivative of degree 0 and 1 is zero.
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, `SIZE(x)` values
!
! Formula:
!   $$ \phi_k'' = P_{k-1}', \quad k \ge 2 $$
!
! Examples
!
! - [test 1](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEval_test_1.F90)
!   a finite difference of the gradient
! - [test 2](|base|UnscaledLobattoPolynomialUtility/examples/UnscaledLobattoLaplacianEval_test_2.F90)

INTERFACE UnscaledLobattoLaplacianEval
  MODULE PURE FUNCTION UnscaledLobattoLaplacianEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! polynomial degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! evaluation points
    REAL(DFP) :: ans(1:SIZE(x))
    !! second derivatives, one entry per point of `x`
  END FUNCTION UnscaledLobattoLaplacianEval2
END INTERFACE UnscaledLobattoLaplacianEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE UnscaledLobattoPolynomialUtility

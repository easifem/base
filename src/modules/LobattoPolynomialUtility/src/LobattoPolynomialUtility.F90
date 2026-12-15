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
! summary: Scaled integrated Legendre basis and Lobatto kernel utilities.
!
! This module evaluates a basis of polynomials on the interval `[-1, 1]`.
! The basis is built from integrated Legendre polynomials.
!
! The first two functions are the endpoint functions. The other functions
! are the interior functions. Each interior function vanishes at both
! endpoints and has unit derivative norm.
!
! The basis is not orthogonal in the mass (L2) sense. Projection onto the
! basis therefore solves a mass matrix system.
!
! In the formulas, $P_n$ is the Legendre polynomial of degree $n$. The
! symbol $\phi_n$ is the Lobatto polynomial of degree $n$.
!
! Formula:
!   $$\phi_0=(1-x)/2,\quad\phi_1=(1+x)/2$$
!   $$\phi_n=(P_n-P_{n-2})/\sqrt{2(2n-1)},\quad n\ge2$$

MODULE LobattoPolynomialUtility
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: LobattoLeadingCoeff
PUBLIC :: LobattoZeros
PUBLIC :: LobattoEval
PUBLIC :: LobattoEvalAll
PUBLIC :: LobattoEvalAll_
PUBLIC :: LobattoKernelEvalAll
PUBLIC :: LobattoKernelEvalAll_
PUBLIC :: LobattoKernelGradientEvalAll
PUBLIC :: LobattoKernelGradientEvalAll_
PUBLIC :: LobattoMonomialExpansionAll
PUBLIC :: LobattoMonomialExpansion

PUBLIC :: LobattoGradientEvalAll
PUBLIC :: LobattoGradientEvalAll_
PUBLIC :: LobattoGradientEval

PUBLIC :: LobattoLaplacianEvalAll
PUBLIC :: LobattoLaplacianEvalAll_
PUBLIC :: LobattoLaplacianEval

PUBLIC :: LobattoMassMatrix
PUBLIC :: LobattoNormSQR
PUBLIC :: LobattoStiffnessMatrix

PUBLIC :: LobattoTransform_

PUBLIC :: Lobatto0, Lobatto1, Lobatto2, Lobatto3, Lobatto4, Lobatto5

PUBLIC :: Lobatto6, Lobatto7, Lobatto8, Lobatto9, Lobatto10

!----------------------------------------------------------------------------
!                                                         LobattoTransform_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the Lobatto basis, using stored
!   basis values.
!
! This routine computes the modal coefficients of a sampled function.
! The coefficients belong to the Lobatto polynomials of degree 0 to `n`.
!
! On input, `coeff` holds the function values at the quadrature points.
! These are not modal coefficients.
!
! The caller supplies the basis values in `PP`. Row `ii` of `PP` holds the
! values of all polynomials at point `ii`. Column `jj` holds polynomial
! `jj` at all points. `PP` needs at least `n + 1` columns.
!
! The routine writes the `n + 1` coefficients to `ans(0:n)` and sets
! `tsize` to `n + 1`.
!
! @note
! The routine does not use `quadType`. Pass the type that matches the
! points and weights.
! @endnote
!
! Formula:
!   $$M c=b,\quad M_{ij}=\int \phi_i \phi_j\,dx,
!   \quad b_j=\sum_k w_k f_k \phi_j(x_k)$$
!
! Examples
!
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_2.F90)
!
! See also: [[LobattoMassMatrix]]

INTERFACE LobattoTransform_
  MODULE SUBROUTINE LobattoTransform1_(n, coeff, PP, w, quadType, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree. The result has `n + 1` coefficients.
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! Function values at the quadrature points.
    !! Its size is the number of quadrature points.
    REAL(DFP), INTENT(IN) :: PP(0:, 0:)
    !! Values of the Lobatto polynomials at the quadrature points.
    !! `PP(ii, jj)` is polynomial `jj` at point `ii`.
    !! It has one row per point and at least `n + 1` columns.
    REAL(DFP), INTENT(IN) :: w(0:)
    !! Quadrature weights, one for each point.
    INTEGER(I4B), INTENT(IN) :: quadType
    !! Quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`. The routine does not use it.
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! Modal coefficients. `ans(jj)` is the coefficient of polynomial
    !! `jj`. The routine fills `ans(0:n)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients written, `n + 1`.
  END SUBROUTINE LobattoTransform1_
END INTERFACE LobattoTransform_

!----------------------------------------------------------------------------
!                                                          LobattoTransform_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project sampled values onto the Lobatto basis, using quadrature
!   points.
!
! This routine computes the modal coefficients of a sampled function.
! The coefficients belong to the Lobatto polynomials of degree 0 to `n`.
!
! On input, `coeff` holds the function values at the quadrature points
! `x`. These are not modal coefficients.
!
! The routine evaluates the basis at `x`, then projects onto it.
! It writes the `n + 1` coefficients to `ans(0:n)` and sets `tsize` to
! `n + 1`.
!
! `x`, `w` and `coeff` must have the same size.
!
! @note
! The routine does not use `quadType`. Pass the type that matches the
! points and weights.
! @endnote
!
! Formula:
!   $$M c=b,\quad M_{ij}=\int \phi_i \phi_j\,dx,
!   \quad b_j=\sum_k w_k f_k \phi_j(x_k)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_2.F90)
!
! See also: [[LobattoTransform1_]]

INTERFACE LobattoTransform_
  MODULE SUBROUTINE LobattoTransform2_(n, coeff, x, w, quadType, ans, &
                                       tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree. The result has `n + 1` coefficients.
    REAL(DFP), INTENT(IN) :: coeff(0:)
    !! Function values at the quadrature points `x`.
    REAL(DFP), INTENT(IN) :: x(0:)
    !! Quadrature points in `[-1, 1]`.
    !! The routine evaluates the basis at these points.
    REAL(DFP), INTENT(IN) :: w(0:)
    !! Quadrature weights, one for each point.
    INTEGER(I4B), INTENT(IN) :: quadType
    !! Quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`. The routine does not use it.
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! Modal coefficients. `ans(jj)` is the coefficient of polynomial
    !! `jj`. The routine fills `ans(0:n)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients written, `n + 1`.
  END SUBROUTINE LobattoTransform2_
END INTERFACE LobattoTransform_

!----------------------------------------------------------------------------
!                                                       LobattoTransform_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Project a function onto the Lobatto basis.
!
! This routine computes the modal coefficients of the function `f`.
! The coefficients belong to the Lobatto polynomials of degree 0 to `n`.
!
! The routine does the following.
!
! 1. It takes `MAX(n, 1) + 2` Legendre quadrature points of type
!    `quadType` on `[-1, 1]`.
! 2. It maps the points to the interval `[x1, x2]`.
! 3. It evaluates `f` at the mapped points.
! 4. It projects the values onto the basis.
!
! The coefficients are written to `ans(0:n)`. The value `tsize` is set to
! `n + 1`.
!
! [[LegendreQuadrature]] also accepts the `GaussLegendre` names of the
! rules. For any other `quadType`, it prints an error, and `ans(0:n)` is
! zero.
!
! @note
! The pointer `f` must be associated before the call.
! @endnote
!
! The rule is exact when `f` is a polynomial of degree at most
! `MAX(n, 1)`, for every `quadType`. For `n = 0` the basis function
! $(1-x)/2$ is linear, so the routine uses at least three points.
!
! Changes:
! - 2026-12-09: the `GaussLegendre` names work, and an unsupported
!   `quadType` gives an error and zero coefficients. Before, the result
!   was undefined.
! - 2026-12-09: for `n = 0` the routine uses three points, not two.
!   Before, `GaussLobatto` gave a wrong coefficient.
!
! Formula:
!   $$M c=b,\quad M_{ij}=\int \phi_i \phi_j\,dx,
!   \quad b_j=\sum_k w_k f_k \phi_j(x_k)$$
!
! Examples
!
! - [test 3](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_3.F90)
! - [test 4](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_4.F90)
!   with `GaussLobatto` points
! - [test 5](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_5.F90)
!   `GaussLegendre` names and an unsupported `quadType`
! - [test 6](|base|LobattoPolynomialUtility/examples/LobattoTransform__test_6.F90)
!   `n = 0` with `GaussLobatto` points on other intervals
!
! See also: [[LobattoTransform2_]]

INTERFACE LobattoTransform_
  MODULE SUBROUTINE LobattoTransform3_(n, f, quadType, x1, x2, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree. The result has `n + 1` coefficients.
    PROCEDURE(iface_1DFunction), POINTER, INTENT(IN) :: f
    !! Function of one variable to project.
    INTEGER(I4B), INTENT(IN) :: quadType
    !! Quadrature type: `Gauss`, `GaussLobatto`, `GaussRadau`,
    !! `GaussRadauLeft` or `GaussRadauRight`, or their `GaussLegendre`
    !! names. The routine uses Legendre quadrature points of this type.
    REAL(DFP), INTENT(IN) :: x1, x2
    !! Left and right ends of the interval on which `f` is sampled.
    REAL(DFP), INTENT(INOUT) :: ans(0:)
    !! Modal coefficients. `ans(jj)` is the coefficient of polynomial
    !! `jj`. The routine fills `ans(0:n)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients written, `n + 1`.
  END SUBROUTINE LobattoTransform3_
END INTERFACE LobattoTransform_

!----------------------------------------------------------------------------
!                                                         LobattoLeadingCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the coefficient of the highest power of a Lobatto
!   polynomial.
!
! This function returns the coefficient of $x^n$ in the Lobatto polynomial
! of degree `n`.
!
! The endpoint functions are linear. For `n = 0` the function returns
! `-0.5`, the coefficient of $x$ in $(1-x)/2$. For `n = 1` it returns
! `0.5`, the coefficient of $x$ in $(1+x)/2$.
!
! @warning
! With 32-bit integers the result is wrong for `n >= 7`.
! The factorials overflow.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - coefficient of the highest power
!
! Formula:
!   $$\phi_n(x)=k_n x^n+\cdots,\quad
!   k_n=\frac{\text{LegendreLeadingCoeff}(n)}{\sqrt{2(2n-1)}},\quad n\ge2$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLeadingCoeff_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoLeadingCoeff_test_2.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION LobattoLeadingCoeff(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Degree of the Lobatto polynomial.
    REAL(DFP) :: ans
    !! Coefficient of the highest power.
  END FUNCTION LobattoLeadingCoeff
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-08
! summary: Square of the L2 norm of a Lobatto polynomial.
!
! This function returns the integral of $\phi_n^2$ over `[-1, 1]`.
! Both endpoint functions, `n = 0` and `n = 1`, give `2/3`.
!
! Returns:
!   ans : REAL(DFP) - square of the norm
!
! Formula:
!   $$\int_{-1}^{1}\phi_n^2\,dx=\frac{2}{(2n-3)(2n+1)},\quad n\ge2$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoNormSQR_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION LobattoNormSQR(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Degree of the Lobatto polynomial.
    REAL(DFP) :: ans
    !! Square of the norm.
  END FUNCTION LobattoNormSQR
END INTERFACE

!----------------------------------------------------------------------------
!                                                              LobattoZeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the zeros of a Lobatto polynomial.
!
! This function returns the `n` zeros of the Lobatto polynomial of degree
! `n`, in increasing order. They are also the `n` Gauss-Lobatto points.
!
! - For `n < 1` the result is an empty array.
! - For `n = 1` the zero is `-1`. The polynomial is $(1+x)/2$.
! - For `n = 2` the zeros are `-1` and `1`.
! - For `n >= 3` the zeros are `-1`, `1` and `n - 2` interior points.
!   The interior points are the roots of the Jacobi polynomial of degree
!   `n - 2` with `alpha = 1` and `beta = 1`.
!
! Returns:
!   ans : REAL(DFP)(n) - the zeros
!
! Formula:
!   $$z_1=-1,\quad z_n=1,\quad P_{n-2}^{(1,1)}(z_i)=0,\quad 1<i<n$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoZeros_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoZeros_test_2.F90)
! - [test 3](|base|LobattoPolynomialUtility/examples/LobattoZeros_test_3.F90)

INTERFACE
  MODULE FUNCTION LobattoZeros(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Degree of the Lobatto polynomial.
    REAL(DFP) :: ans(n)
    !! The zeros, in increasing order.
  END FUNCTION LobattoZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                             LobattoEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one Lobatto polynomial at a point.
!
! This function evaluates the Lobatto polynomial of degree `n` at the
! point `x`.
!
! - For `n = 0` the polynomial is $(1-x)/2$.
! - For `n = 1` the polynomial is $(1+x)/2$.
! - For `n >= 2` the polynomial is $(P_n-P_{n-2})/\sqrt{2(2n-1)}$.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$y=\phi_n(x)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoEval_test_1.F90)
!
! See also: [[LobattoEvalAll]]

INTERFACE LobattoEval
  MODULE PURE FUNCTION LobattoEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Degree of the Lobatto polynomial, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the polynomial at `x`.
  END FUNCTION LobattoEval1
END INTERFACE LobattoEval

!----------------------------------------------------------------------------
!                                                          LobattoEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate one Lobatto polynomial at many points.
!
! This function evaluates the Lobatto polynomial of degree `n` at every
! entry of the vector `x`.
!
! - For `n = 0` the polynomial is $(1-x)/2$.
! - For `n = 1` the polynomial is $(1+x)/2$.
! - For `n >= 2` the polynomial is $(P_n-P_{n-2})/\sqrt{2(2n-1)}$.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - values of the polynomial at the points
!
! Formula:
!   $$y_i=\phi_n(x_i)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoEval_test_1.F90)
!
! See also: [[LobattoEvalAll]]

INTERFACE LobattoEval
  MODULE PURE FUNCTION LobattoEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Degree of the Lobatto polynomial, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(SIZE(x))
    !! Values of the polynomial at the points `x`.
  END FUNCTION LobattoEval2
END INTERFACE LobattoEval

!----------------------------------------------------------------------------
!                                                             LobattoEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate all Lobatto polynomials up to degree n at a point.
!
! This function evaluates the Lobatto polynomials of degree 0 to `n` at
! the point `x`. It returns `n + 1` values.
!
! The entry `ans(j + 1)` is the polynomial of degree `j`. Hence `ans(1)`
! and `ans(2)` are the two endpoint functions.
!
! Returns:
!   ans : REAL(DFP)(n + 1) - values of the polynomials at `x`
!
! Formula:
!   $$ans_{j+1}=\phi_j(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoEvalAll_test_2.F90)
!
! See also: [[LobattoEvalAll_]]

INTERFACE LobattoEvalAll
  MODULE PURE FUNCTION LobattoEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(n + 1)
    !! Values of the polynomials of degree 0 to `n` at `x`.
  END FUNCTION LobattoEvalAll1
END INTERFACE LobattoEvalAll

!----------------------------------------------------------------------------
!                                                            LobattoEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Lobatto polynomials 0 to n at a point, into storage.
!
! This routine evaluates the Lobatto polynomials of degree 0 to `n` at
! the point `x`. It writes them into `ans` and does not allocate.
!
! The entry `ans(j + 1)` is the polynomial of degree `j`. The routine
! sets `tsize = n + 1` and writes only `ans(1:tsize)`.
!
! @note
! `ans` must have at least `n + 1` entries. The routine does not check
! this.
! @endnote
!
! Formula:
!   $$ans_{j+1}=\phi_j(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoEvalAll__test_2.F90)
!
! See also: [[LobattoEvalAll]]

INTERFACE LobattoEvalAll_
  MODULE PURE SUBROUTINE LobattoEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Polynomial values, `ans(j + 1)` is the polynomial of degree `j`.
    !! Active part is `ans(1:n + 1)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of active entries, `n + 1`.
  END SUBROUTINE LobattoEvalAll1_
END INTERFACE LobattoEvalAll_

!----------------------------------------------------------------------------
!                                                           LobattoEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Lobatto polynomials of degree 0 to n at many points.
!
! This function evaluates the Lobatto polynomials of degree 0 to `n` at
! each point of `x`. It returns a matrix with `SIZE(x)` rows and `n + 1`
! columns.
!
! Row `i` belongs to the point `x(i)`. Column `j + 1` holds the
! polynomial of degree `j`. Hence the first two columns are the endpoint
! functions.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x), n + 1) - values of the polynomials
!
! Formula:
!   $$ans_{i,j+1}=\phi_j(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoEvalAll_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoEvalAll_test_2.F90)
!
! See also: [[LobattoEvalAll_]]

INTERFACE LobattoEvalAll
  MODULE PURE FUNCTION LobattoEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! Polynomial values, `ans(i, j + 1)` is the polynomial of degree `j`
    !! at `x(i)`.
  END FUNCTION LobattoEvalAll2
END INTERFACE LobattoEvalAll

!----------------------------------------------------------------------------
!                                                            LobattoEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Lobatto polynomials of degree 0 to n, into storage.
!
! This routine evaluates the Lobatto polynomials of degree 0 to `n` at
! each point of `x`. It writes them into `ans` and does not allocate.
!
! Row `i` of `ans` belongs to the point `x(i)`. Column `j + 1` holds the
! polynomial of degree `j`. The routine sets `nrow = SIZE(x)` and
! `ncol = n + 1`. It writes only `ans(1:nrow, 1:ncol)`.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns. The
! routine does not check this.
! @endnote
!
! Formula:
!   $$ans_{i,j+1}=\phi_j(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoEvalAll__test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoEvalAll__test_2.F90)
!   also with storage that is too large
!
! See also: [[LobattoEvalAll]]

INTERFACE LobattoEvalAll_
  MODULE PURE SUBROUTINE LobattoEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Polynomial values, `ans(i, j + 1)` is the polynomial of degree `j`
    !! at `x(i)`. Active part is `ans(1:SIZE(x), 1:n + 1)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of active rows, `SIZE(x)`, and columns, `n + 1`.
  END SUBROUTINE LobattoEvalAll2_
END INTERFACE LobattoEvalAll_

!----------------------------------------------------------------------------
!                                                      LobattoKernelEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Lobatto kernel functions.
!
! This function evaluates the Lobatto kernel functions of degree 0 to
! `n` at each point of `x`. It returns a matrix with `SIZE(x)` rows and
! `n + 1` columns.
!
! Column `j` holds the kernel function `K_j`. Column numbering starts at
! 0. Row `i` belongs to the point `x(i)`.
!
! Kernel function `K_j` times `(1 - x**2) / 4` is the Lobatto polynomial
! of degree `j + 2`.
!
! Here `C_j^{3/2}` is the ultraspherical polynomial of degree `j` with
! parameter 3/2.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x), 0:n) - values of the kernel functions
!
! Formula:
!   $$ans_{i,j}=K_j(x_i),\quad 0\le j\le n$$
!
!   $$K_j(x)=-\frac{\sqrt{8(2j+3)}}{(j+1)(j+2)}C_j^{3/2}(x)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoKernelEvalAll_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoKernelEvalAll_test_2.F90)
!
! See also: [[LobattoKernelEvalAll_]]

INTERFACE LobattoKernelEvalAll
  MODULE PURE FUNCTION LobattoKernelEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest kernel degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:SIZE(x), 0:n)
    !! Kernel function values, `ans(i, j)` is `K_j` at `x(i)`.
  END FUNCTION LobattoKernelEvalAll1
END INTERFACE LobattoKernelEvalAll

!----------------------------------------------------------------------------
!                                                      LobattoKernelEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate Lobatto kernel functions, into existing storage.
!
! This routine evaluates the Lobatto kernel functions of degree 0 to `n`
! at each point of `x`. It writes them into `ans` and does not allocate.
!
! Column `j` of `ans` holds the kernel function `K_j`. Column numbering
! starts at 0. The routine sets `nrow = SIZE(x)` and `ncol = n + 1`. The
! values are in `ans(1:nrow, 0:n)`. Other entries of `ans` stay
! unchanged.
!
! Kernel function `K_j` times `(1 - x**2) / 4` is the Lobatto polynomial
! of degree `j + 2`.
!
! Here `C_j^{3/2}` is the ultraspherical polynomial of degree `j` with
! parameter 3/2.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns. The
! routine does not check this.
! @endnote
!
! Formula:
!   $$ans_{i,j}=K_j(x_i),\quad 0\le j\le n$$
!
!   $$K_j(x)=-\frac{\sqrt{8(2j+3)}}{(j+1)(j+2)}C_j^{3/2}(x)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoKernelEvalAll__test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoKernelEvalAll__test_2.F90)
!   storage larger than needed, extra entries stay unchanged
!
! See also: [[LobattoKernelEvalAll]]

INTERFACE LobattoKernelEvalAll_
  MODULE PURE SUBROUTINE LobattoKernelEvalAll1_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest kernel degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(1:, 0:)
    !! Kernel function values, `ans(i, j)` is `K_j` at `x(i)`.
    !! Active part is `ans(1:SIZE(x), 0:n)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of active rows, `SIZE(x)`, and columns, `n + 1`.
  END SUBROUTINE LobattoKernelEvalAll1_
END INTERFACE LobattoKernelEvalAll_

!----------------------------------------------------------------------------
!                                               LobattoKernelGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate derivatives of Lobatto kernel functions.
!
! This function evaluates the first derivatives of the Lobatto kernel
! functions of degree 0 to `n` at each point of `x`. It returns a matrix
! with `SIZE(x)` rows and `n + 1` columns.
!
! Column `j` holds the derivative of the kernel function `K_j`. Column
! numbering starts at 0. Row `i` belongs to the point `x(i)`.
!
! Here `C_j^{3/2}` is the ultraspherical polynomial of degree `j` with
! parameter 3/2.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x), 0:n) - derivatives of the kernel functions
!
! Formula:
!   $$ans_{i,j}=K_j'(x_i),\quad 0\le j\le n$$
!
!   $$K_j(x)=-\frac{\sqrt{8(2j+3)}}{(j+1)(j+2)}C_j^{3/2}(x)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoKernelGradientEvalAll_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoKernelGradientEvalAll_test_2.F90)
!
! See also: [[LobattoKernelGradientEvalAll_]]

INTERFACE LobattoKernelGradientEvalAll
  MODULE PURE FUNCTION LobattoKernelGradientEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest kernel degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:SIZE(x), 0:n)
    !! Derivatives of the kernel functions, `ans(i, j)` is the derivative
    !! of `K_j` at `x(i)`.
  END FUNCTION LobattoKernelGradientEvalAll1
END INTERFACE LobattoKernelGradientEvalAll

!----------------------------------------------------------------------------
!                                               LobattoKernelGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate derivatives of Lobatto kernel functions, into storage.
!
! This routine evaluates the first derivatives of the Lobatto kernel
! functions of degree 0 to `n` at each point of `x`. It writes them
! into `ans` and does not allocate.
!
! Column `j` of `ans` holds the derivative of the kernel function `K_j`.
! Column numbering starts at 0. The routine sets `nrow = SIZE(x)` and
! `ncol = n + 1`. It writes only `ans(1:nrow, 0:n)`.
!
! Here `C_j^{3/2}` is the ultraspherical polynomial of degree `j` with
! parameter 3/2.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns. The
! routine does not check this.
! @endnote
!
! Formula:
!   $$ans_{i,j}=K_j'(x_i),\quad 0\le j\le n$$
!
!   $$K_j(x)=-\frac{\sqrt{8(2j+3)}}{(j+1)(j+2)}C_j^{3/2}(x)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoKernelGradientEvalAll__test_1.F90)
!
! See also: [[LobattoKernelGradientEvalAll]]

INTERFACE LobattoKernelGradientEvalAll_
  MODULE PURE SUBROUTINE LobattoKernelGradientEvalAll1_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest kernel degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(1:, 0:)
    !! Derivatives of the kernel functions, `ans(i, j)` is the derivative
    !! of `K_j` at `x(i)`. Active part is `ans(1:SIZE(x), 0:n)`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of active rows, `SIZE(x)`.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of active columns, `n + 1`.
  END SUBROUTINE LobattoKernelGradientEvalAll1_
END INTERFACE LobattoKernelGradientEvalAll_

!----------------------------------------------------------------------------
!                                             LobattoMonomialExpansionAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Expand Lobatto polynomials of degree 0 to n in monomials.
!
! This function returns the monomial coefficients of the Lobatto
! polynomials of degree 0 to `n`. It returns a matrix with
! `MAX(n, 1) + 1` rows and `n + 1` columns.
!
! Column `j + 1` holds polynomial `j`. Row `k + 1` holds the coefficient
! of `x**k`. Polynomials 0 and 1 are both linear. Entries for powers above
! the degree are zero.
!
! For `n >= 1` the matrix is square. For `n = 0` it has two rows, so it
! holds both terms of the polynomial $(1-x)/2$.
!
! Changes:
! - 2026-12-09: for `n = 0` the result has two rows, `1/2` and `-1/2`.
!   Before, it had one row and lost the `x` term.
!
! Returns:
!   ans : REAL(DFP)(MAX(n, 1) + 1, n + 1) - coefficients, one column per
!   polynomial
!
! Formula:
!   $$\phi_j(x)=\sum_{k=0}^{\max(n,1)} ans_{k+1,j+1}x^k$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoMonomialExpansionAll_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoMonomialExpansionAll_test_2.F90)
!   `n = 0` and agreement with [[LobattoEval]]
!
! See also: [[LobattoMonomialExpansion]]

INTERFACE
  MODULE PURE FUNCTION LobattoMonomialExpansionAll(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP) :: ans(1:MAX(n, 1) + 1, 1:n + 1)
    !! Monomial coefficients, `ans(k + 1, j + 1)` multiplies `x**k` in
    !! the polynomial of degree `j`.
  END FUNCTION LobattoMonomialExpansionAll
END INTERFACE

!----------------------------------------------------------------------------
!                                             LobattoMonomialExpansion
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Expand one Lobatto polynomial in monomials.
!
! This function returns the monomial coefficients of the Lobatto
! polynomial of degree `n`. The coefficients are in increasing order of
! the power of `x`. The result has `MAX(n, 1) + 1` entries.
!
! For `n = 0` the polynomial $(1-x)/2$ is linear, so the result is
! `[1/2, -1/2]`.
!
! Changes:
! - 2026-12-09: for `n = 0` the result has two entries. Before, it had
!   one entry and lost the `x` term.
!
! Returns:
!   ans : REAL(DFP)(MAX(n, 1) + 1) - coefficients, `ans(k + 1)` multiplies
!   `x**k`
!
! Formula:
!   $$\phi_n(x)=\sum_{k=0}^{\max(n,1)} ans_{k+1}x^k$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoMonomialExpansion_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoMonomialExpansion_test_2.F90)
!   `n = 0` and agreement with [[LobattoEval]]
!
! See also: [[LobattoMonomialExpansionAll]]

INTERFACE
  MODULE PURE FUNCTION LobattoMonomialExpansion(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Degree of the polynomial, `n >= 0`.
    REAL(DFP) :: ans(1:MAX(n, 1) + 1)
    !! Monomial coefficients, `ans(k + 1)` is the coefficient of `x**k`.
  END FUNCTION LobattoMonomialExpansion
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of Lobatto polynomials at a point.
!
! This function evaluates the first derivatives of the Lobatto
! polynomials of degree 0 to `n` at the point `x`. It returns `n + 1`
! values.
!
! The entry `ans(j + 1)` is the derivative of the polynomial of degree
! `j`. Hence `ans(1)` and `ans(2)` are `-1/2` and `1/2`.
!
! Returns:
!   ans : REAL(DFP)(n + 1) - derivatives of the polynomials at `x`
!
! Formula:
!   $$ans_{j+1}=\phi_j'(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoGradientEvalAll_test_2.F90)
!
! See also: [[LobattoGradientEvalAll_]]

INTERFACE LobattoGradientEvalAll
  MODULE PURE FUNCTION LobattoGradientEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:n + 1)
    !! First derivatives of the polynomials of degree 0 to `n` at `x`.
  END FUNCTION LobattoGradientEvalAll1
END INTERFACE LobattoGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of Lobatto polynomials at a
!   point, into storage.
!
! Evaluates the first derivatives of the Lobatto polynomials of degree
! 0 to `n` at the point `x`.
! It writes them into `ans` and does not allocate.
!
! The entry `ans(j + 1)` is the derivative of the degree `j` polynomial.
! The routine sets `tsize = n + 1` and writes only `ans(1:tsize)`.
!
! @note
! `ans` must have at least `n + 1` entries. The routine does not check
! this.
! @endnote
!
! Formula:
!   $$ans_{j+1}=\phi_j'(x),\quad 0\le j\le n$$
!
! Examples
!
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoGradientEvalAll__test_2.F90)
!
! See also: [[LobattoGradientEvalAll]]

INTERFACE LobattoGradientEvalAll_
  MODULE PURE SUBROUTINE LobattoGradientEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Derivatives, `ans(j + 1)` belongs to degree `j`.
    !! Active part is `ans(1:n + 1)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of active entries, `n + 1`.
  END SUBROUTINE LobattoGradientEvalAll1_
END INTERFACE LobattoGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of Lobatto polynomials at many
!   points.
!
! Evaluates the first derivatives of the Lobatto polynomials of degree
! 0 to `n` at all points of `x`.
! It returns a matrix with `SIZE(x)` rows and `n + 1` columns.
!
! The entry `ans(i, j + 1)` is the derivative of the degree `j`
! polynomial at `x(i)`.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x), n + 1) - derivatives at the points
!
! Formula:
!   $$ans_{i,j+1}=\phi_j'(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoGradientEvalAll_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoGradientEvalAll_test_2.F90)
!
! See also: [[LobattoGradientEvalAll_]]

INTERFACE LobattoGradientEvalAll
  MODULE PURE FUNCTION LobattoGradientEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! Derivatives, `ans(i, j + 1)` belongs to `x(i)` and degree `j`.
  END FUNCTION LobattoGradientEvalAll2
END INTERFACE LobattoGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate first derivatives of Lobatto polynomials, into a
!   matrix.
!
! Evaluates the first derivatives of the Lobatto polynomials of degree
! 0 to `n` at all points of `x`.
! It writes them into `ans` and does not allocate.
!
! The entry `ans(i, j + 1)` is the derivative of the degree `j`
! polynomial at `x(i)`.
! The routine sets `nrow = SIZE(x)` and `ncol = n + 1`.
! It writes only `ans(1:nrow, 1:ncol)`.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! The routine does not check this.
! @endnote
!
! Formula:
!   $$ans_{i,j+1}=\phi_j'(x_i),\quad 0\le j\le n$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoGradientEvalAll__test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoGradientEvalAll__test_2.F90)
!
! See also: [[LobattoGradientEvalAll]]

INTERFACE LobattoGradientEvalAll_
  MODULE PURE SUBROUTINE LobattoGradientEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Derivatives, `ans(i, j + 1)` belongs to `x(i)` and degree `j`.
    !! Active part is `ans(1:SIZE(x), 1:n + 1)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of active rows `SIZE(x)` and columns `n + 1`.
  END SUBROUTINE LobattoGradientEvalAll2_
END INTERFACE LobattoGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of one Lobatto polynomial at a
!   point.
!
! Returns the first derivative of the Lobatto polynomial of degree `n`
! at the point `x`.
! The derivative of degree 0 is `-1/2`, and that of degree 1 is `1/2`.
!
! Returns:
!   ans : REAL(DFP) - derivative at `x`
!
! Formula:
!   $$ans=\phi_n'(x)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoGradientEval_test_1.F90)
!
! See also: [[LobattoGradientEvalAll]]

INTERFACE LobattoGradientEval
  MODULE PURE FUNCTION LobattoGradientEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Derivative of the degree `n` polynomial at `x`.
  END FUNCTION LobattoGradientEval1
END INTERFACE LobattoGradientEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the first derivative of one Lobatto polynomial at
!   many points.
!
! Returns the first derivative of the Lobatto polynomial of degree `n`
! at each point of `x`.
! The derivative of degree 0 is `-1/2`, and that of degree 1 is `1/2`.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - derivative at each point
!
! Formula:
!   $$ans_i=\phi_n'(x_i)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoGradientEval_test_1.F90)
!
! See also: [[LobattoGradientEvalAll]]

INTERFACE LobattoGradientEval
  MODULE PURE FUNCTION LobattoGradientEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:SIZE(x))
    !! Derivative at each point, `ans(i)` belongs to `x(i)`.
  END FUNCTION LobattoGradientEval2
END INTERFACE LobattoGradientEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the mass matrix on the biunit interval.
!
! Returns the mass matrix of the Lobatto polynomials of degree 0 to
! `n` on the interval `[-1, 1]`.
! Row and column `j + 1` belong to the polynomial of degree `j`.
!
! The matrix is symmetric. Only the diagonal and a few off-diagonals
! are nonzero.
!
! Returns:
!   ans : REAL(DFP)(n + 1, n + 1) - the matrix
!
! Formula:
!   $$M_{ij}=\int_{-1}^{1}\phi_i(x)\phi_j(x)\,dx$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoMassMatrix_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoMassMatrix_test_2.F90)
!
! See also: [[LobattoStiffnessMatrix]]

INTERFACE
  MODULE PURE FUNCTION LobattoMassMatrix(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP) :: ans(n + 1, n + 1)
    !! Mass matrix, `ans(i + 1, j + 1)` pairs degrees `i` and `j`.
  END FUNCTION LobattoMassMatrix
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the stiffness matrix on the biunit interval.
!
! Returns the stiffness matrix of the Lobatto polynomials of degree 0
! to `n` on the interval `[-1, 1]`.
! Row and column `j + 1` belong to the polynomial of degree `j`.
!
! The matrix is symmetric. It equals the identity matrix, except for
! the upper left block, which is `[1/2, -1/2; -1/2, 1/2]`.
! For `n = 0` the matrix is the single value `1/2`.
!
! Returns:
!   ans : REAL(DFP)(n + 1, n + 1) - the matrix
!
! Formula:
!   $$K_{ij}=\int_{-1}^{1}\phi_i'(x)\phi_j'(x)\,dx$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoStiffnessMatrix_test_1.F90)
! - [test 2](|base|LobattoPolynomialUtility/examples/LobattoStiffnessMatrix_test_2.F90)
!
! See also: [[LobattoMassMatrix]]

INTERFACE
  MODULE PURE FUNCTION LobattoStiffnessMatrix(n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP) :: ans(n + 1, n + 1)
    !! Stiffness matrix, `ans(i + 1, j + 1)` pairs degrees `i` and `j`.
  END FUNCTION LobattoStiffnessMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Lobatto0
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 0 Lobatto polynomial.
!
! Returns the degree 0 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=0, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_0(x)=\frac{1-x}{2}$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto0_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto0(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 0 polynomial at `x`.
  END FUNCTION Lobatto0
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 1 Lobatto polynomial.
!
! Returns the degree 1 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=1, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_1(x)=\frac{1+x}{2}$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto1_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto1(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 1 polynomial at `x`.
  END FUNCTION Lobatto1
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 2 Lobatto polynomial.
!
! Returns the degree 2 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=2, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_2(x)=\frac{\sqrt{6}}{4}(x^2-1)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto2_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto2(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 2 polynomial at `x`.
  END FUNCTION Lobatto2
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto3
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 3 Lobatto polynomial.
!
! Returns the degree 3 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=3, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_3(x)=\frac{\sqrt{10}}{4}x(x^2-1)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto3_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto3(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 3 polynomial at `x`.
  END FUNCTION Lobatto3
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto4
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 4 Lobatto polynomial.
!
! Returns the degree 4 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=4, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_4(x)=\frac{\sqrt{14}}{16}(x^2-1)(5x^2-1)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto4_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto4(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 4 polynomial at `x`.
  END FUNCTION Lobatto4
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 5 Lobatto polynomial.
!
! Returns the degree 5 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=5, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_5(x)=\frac{3\sqrt{2}}{16}x(x^2-1)(7x^2-3)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto5_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto5(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 5 polynomial at `x`.
  END FUNCTION Lobatto5
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto6
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 6 Lobatto polynomial.
!
! Returns the degree 6 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=6, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_6(x)=\frac{\sqrt{22}}{32}(x^2-1)(21x^4-14x^2+1)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto6_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto6(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 6 polynomial at `x`.
  END FUNCTION Lobatto6
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto7
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 7 Lobatto polynomial.
!
! Returns the degree 7 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=7, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_7(x)=\frac{\sqrt{26}}{32}x(x^2-1)(33x^4-30x^2+5)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto7_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto7(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 7 polynomial at `x`.
  END FUNCTION Lobatto7
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto8
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 8 Lobatto polynomial.
!
! Returns the degree 8 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=8, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_8(x)=\frac{\sqrt{30}}{256}(x^2-1)
!   (429x^6-495x^4+135x^2-5)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto8_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto8(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 8 polynomial at `x`.
  END FUNCTION Lobatto8
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto9
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 9 Lobatto polynomial.
!
! Returns the degree 9 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=9, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_9(x)=\frac{\sqrt{34}}{256}x(x^2-1)
!   (715x^6-1001x^4+385x^2-35)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto9_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto9(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 9 polynomial at `x`.
  END FUNCTION Lobatto9
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Lobatto10
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Evaluate the fixed degree 10 Lobatto polynomial.
!
! Returns the degree 10 Lobatto polynomial at `x`.
! It equals `LobattoEval(n=10, x=x)`, written in closed form.
!
! Returns:
!   ans : REAL(DFP) - value of the polynomial at `x`
!
! Formula:
!   $$\phi_{10}(x)=\frac{\sqrt{38}}{512}(x^2-1)
!   (2431x^8-4004x^6+2002x^4-308x^2+7)$$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/Lobatto10_test_1.F90)
!
! See also: [[LobattoEval]]

INTERFACE
  MODULE PURE FUNCTION Lobatto10(x) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Value of the degree 10 polynomial at `x`.
  END FUNCTION Lobatto10
END INTERFACE

!----------------------------------------------------------------------------
!                                                    LobattoLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of the Lobatto polynomials of degree 0 to n
!
! Returns the second derivatives of the Lobatto polynomials of degree 0
! to `n` at the point `x`.
! Entry `k + 1` of `ans` belongs to the polynomial of degree `k`.
! The second derivative is zero for degrees 0 and 1.
!
! For `k >= 2`, the second derivative is a scaled Legendre derivative:
! $$ \phi_k'' = \sqrt{(2k - 1) / 2} \, P_{k-1}' $$
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP)(n + 1) - second derivatives at `x`
!
! Formula:
!   $$ ans_{k+1} = \phi_k''(x), \quad k = 0, 1, \ldots, n $$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLaplacianEvalAll_test_1.F90)
!
! See also: [[LobattoLaplacianEvalAll_]]

INTERFACE LobattoLaplacianEvalAll
  MODULE PURE FUNCTION LobattoLaplacianEvalAll1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:n + 1)
    !! Second derivatives of the degrees 0 to `n` at `x`.
  END FUNCTION LobattoLaplacianEvalAll1
END INTERFACE LobattoLaplacianEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of the Lobatto polynomials at one point,
!   without allocation
!
! Fills `ans` with the second derivatives of the Lobatto polynomials of
! degree 0 to `n` at the point `x`.
! Entry `k + 1` of `ans` belongs to the polynomial of degree `k`.
! The routine sets `tsize` to `n + 1`.
! It does not change the entries of `ans` after `tsize`.
! The second derivative is zero for degrees 0 and 1.
!
! For `k >= 2`, the second derivative is a scaled Legendre derivative:
! $$ \phi_k'' = \sqrt{(2k - 1) / 2} \, P_{k-1}' $$
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ ans_{k+1} = \phi_k''(x), \quad k = 0, 1, \ldots, n $$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLaplacianEvalAll__test_1.F90)
!
! See also: [[LobattoLaplacianEvalAll]]

INTERFACE LobattoLaplacianEvalAll_
  MODULE PURE SUBROUTINE LobattoLaplacianEvalAll1_(n, x, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Second derivatives of the degrees 0 to `n` at `x`.
    !! The size must be at least `n + 1`. Entries `1:tsize` are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries set in `ans`, equal to `n + 1`.
  END SUBROUTINE LobattoLaplacianEvalAll1_
END INTERFACE LobattoLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                    LobattoLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of the Lobatto polynomials at many points
!
! Returns the second derivatives of the Lobatto polynomials of degree 0
! to `n` at each point of `x`.
! Row `i` belongs to the point `x(i)`.
! Column `k + 1` belongs to the polynomial of degree `k`.
! The second derivative is zero for degrees 0 and 1.
!
! For `k >= 2`, the second derivative is a scaled Legendre derivative:
! $$ \phi_k'' = \sqrt{(2k - 1) / 2} \, P_{k-1}' $$
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x), n + 1) - second derivatives at the points
!
! Formula:
!   $$ ans_{i,k+1} = \phi_k''(x_i), \quad k = 0, 1, \ldots, n $$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLaplacianEvalAll_test_1.F90)
!
! See also: [[LobattoLaplacianEvalAll_]]

INTERFACE LobattoLaplacianEvalAll
  MODULE PURE FUNCTION LobattoLaplacianEvalAll2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:SIZE(x), 1:n + 1)
    !! Second derivatives, one row per point, one column per degree.
  END FUNCTION LobattoLaplacianEvalAll2
END INTERFACE LobattoLaplacianEvalAll

!----------------------------------------------------------------------------
!                                                    LobattoLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivatives of the Lobatto polynomials at many points,
!   without allocation
!
! Fills `ans` with the second derivatives of the Lobatto polynomials of
! degree 0 to `n` at each point of `x`.
! Row `i` belongs to the point `x(i)`.
! Column `k + 1` belongs to the polynomial of degree `k`.
! The routine sets `nrow` to `SIZE(x)` and `ncol` to `n + 1`.
! It does not change the entries of `ans` outside these ranges.
! The second derivative is zero for degrees 0 and 1.
!
! For `k >= 2`, the second derivative is a scaled Legendre derivative:
! $$ \phi_k'' = \sqrt{(2k - 1) / 2} \, P_{k-1}' $$
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Formula:
!   $$ ans_{i,k+1} = \phi_k''(x_i), \quad k = 0, 1, \ldots, n $$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLaplacianEvalAll__test_1.F90)
!
! See also: [[LobattoLaplacianEvalAll]]

INTERFACE LobattoLaplacianEvalAll_
  MODULE PURE SUBROUTINE LobattoLaplacianEvalAll2_(n, x, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! Highest polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Second derivatives. The shape must be at least `SIZE(x)` by
    !! `n + 1`. Entries `1:nrow, 1:ncol` are set.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns set in `ans`.
    !! They equal `SIZE(x)` and `n + 1`.
  END SUBROUTINE LobattoLaplacianEvalAll2_
END INTERFACE LobattoLaplacianEvalAll_

!----------------------------------------------------------------------------
!                                                       LobattoLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the Lobatto polynomial of degree n
!
! Returns the second derivative of the Lobatto polynomial of degree `n`
! at the point `x`.
! The result is zero for `n` equal to 0 or 1.
!
! For `n >= 2`, the second derivative is a scaled Legendre derivative:
! $$ \phi_n'' = \sqrt{(2n - 1) / 2} \, P_{n-1}' $$
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP) - second derivative at `x`
!
! Formula:
!   $$ ans = \phi_n''(x) $$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLaplacianEval_test_1.F90)
!
! See also: [[LobattoLaplacianEvalAll]]

INTERFACE LobattoLaplacianEval
  MODULE PURE FUNCTION LobattoLaplacianEval1(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x
    !! Point at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans
    !! Second derivative of the degree `n` polynomial at `x`.
  END FUNCTION LobattoLaplacianEval1
END INTERFACE LobattoLaplacianEval

!----------------------------------------------------------------------------
!                                                       LobattoLaplacianEval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Second derivative of the Lobatto polynomial of degree n at
!   many points
!
! Returns the second derivative of the Lobatto polynomial of degree `n`
! at each point of `x`.
! Entry `i` of the result belongs to the point `x(i)`.
! The result is zero for `n` equal to 0 or 1.
!
! For `k >= 2`, the second derivative is a scaled Legendre derivative:
! $$ \phi_k'' = \sqrt{(2k - 1) / 2} \, P_{k-1}' $$
!
! Changes:
! - 2026-12-09: implemented; the body was empty before.
!
! Returns:
!   ans : REAL(DFP)(SIZE(x)) - second derivative at each point
!
! Formula:
!   $$ ans_i = \phi_n''(x_i) $$
!
! Examples
!
! - [test 1](|base|LobattoPolynomialUtility/examples/LobattoLaplacianEval_test_1.F90)
!
! See also: [[LobattoLaplacianEvalAll]]

INTERFACE LobattoLaplacianEval
  MODULE PURE FUNCTION LobattoLaplacianEval2(n, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! Polynomial degree, `n >= 0`.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points at which to evaluate, normally in `[-1, 1]`.
    REAL(DFP) :: ans(1:SIZE(x))
    !! Second derivative of the degree `n` polynomial at each point.
  END FUNCTION LobattoLaplacianEval2
END INTERFACE LobattoLaplacianEval

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LobattoPolynomialUtility

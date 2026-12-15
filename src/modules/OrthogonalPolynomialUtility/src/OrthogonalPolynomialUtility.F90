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
! summary: Series sums and basis evaluation for orthogonal polynomials.
!
! This module sums series with Clenshaw's recurrence. It also evaluates
! the basis functions of a polynomial family, with their gradients and
! Laplacians. The families are monomials, orthogonal polynomials and
! Lobatto functions.
!
! An integer argument selects the family. Its values are the components
! of `TypePolynomialOpt` from `BaseType`. The documentation calls that
! constant `poly`. The `Orthogonal` routines evaluate the basis on a
! reference element. For the Laplacian on a reference element, only
! `Line` works.
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_1.F90)
!   for `EvalAllOrthopol`
! - [test 1](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_1.F90)
!   for `Clenshaw`
!
! See also: [[EvalAllOrthopol]], [[Clenshaw]]

MODULE OrthogonalPolynomialUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: Clenshaw
PUBLIC :: ChebClenshaw
PUBLIC :: JacobiMatrix
PUBLIC :: EvalAllOrthopol
PUBLIC :: EvalAllOrthopol_
PUBLIC :: GradientEvalAllOrthopol
PUBLIC :: GradientEvalAllOrthopol_

PUBLIC :: OrthogonalEvalAll_
PUBLIC :: OrthogonalEvalAll
PUBLIC :: OrthogonalGradientEvalAll_
PUBLIC :: OrthogonalGradientEvalAll

PUBLIC :: LaplacianEvalAllOrthopol
PUBLIC :: LaplacianEvalAllOrthopol_
PUBLIC :: OrthogonalLaplacianEvalAll_
PUBLIC :: OrthogonalLaplacianEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Sums a series of recurrence polynomials at one point.
!
! Evaluates the series of `c(j) * p_j(x)` at the point `x`.
! The polynomials `p_j` follow a three-term recurrence. Clenshaw's
! backward recurrence gives the sum without computing each `p_j`.
!
! The recurrence is
! `p_{k+1}(x) = (x - alpha(k)) p_k(x) - beta(k) p_{k-1}(x)`,
! with `p_0 = y0` and `p_{-1} = ym1`.
!
! @note
! `alpha`, `beta` and `c` are indexed from 0. They must have the same
! size, `n + 1`, where `n` is the highest degree in the series.
! @endnote
!
! If `c` is empty, the series is empty and the function returns 0.
!
! Changes:
!   2026-12-08: An empty `c` gives 0. Before, it read out of bounds.
!
! Returns:
!   ans : REAL(DFP) - series value at `x`
!
! Formula:
!   $$ s(x) = \sum_{j=0}^{n} c_j p_j(x) $$
!
! Examples
!
! - [test 2](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_2.F90)
!   includes the scalar and array versions
! - [test 3](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_3.F90)
!   empty series
!
! See also: [[ChebClenshaw]]

INTERFACE Clenshaw
  MODULE PURE FUNCTION Clenshaw_1(x, alpha, beta, y0, ym1, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: alpha(0:)
    !! recurrence coefficients `alpha`, indexed from 0
    REAL(DFP), INTENT(IN) :: beta(0:)
    !! recurrence coefficients `beta`, indexed from 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: y0
    !! value of `p_0`, default 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: ym1
    !! value of `p_{-1}`, default 0
    REAL(DFP), INTENT(IN) :: c(0:)
    !! series coefficients, indexed from degree 0
    REAL(DFP) :: ans
    !! series value at `x`
  END FUNCTION Clenshaw_1
END INTERFACE Clenshaw

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Sums a series of recurrence polynomials at several points.
!
! Evaluates the series of `c(j) * p_j(x)` at each point of `x`.
! The polynomials `p_j` follow a three-term recurrence. Clenshaw's
! backward recurrence gives the sum without computing each `p_j`.
!
! The recurrence is
! `p_{k+1}(x) = (x - alpha(k)) p_k(x) - beta(k) p_{k-1}(x)`,
! with `p_0 = y0` and `p_{-1} = ym1`.
!
! @note
! `alpha`, `beta` and `c` are indexed from 0. They must have the same
! size, `n + 1`, where `n` is the highest degree in the series.
! @endnote
!
! If `c` is empty, the series is empty and the function returns zeros.
!
! Changes:
!   2026-12-08: An empty `c` gives zeros. Before, it read out of bounds.
!
! Returns:
!   ans : REAL(DFP) - series value at each point, size `SIZE(x)`
!
! Formula:
!   $$ s(x) = \sum_{j=0}^{n} c_j p_j(x) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_2.F90)
! - [test 3](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_3.F90)
!   empty series
!
! See also: [[ChebClenshaw]]

INTERFACE Clenshaw
  MODULE PURE FUNCTION Clenshaw_2(x, alpha, beta, y0, ym1, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: alpha(0:)
    !! recurrence coefficients `alpha`, indexed from 0
    REAL(DFP), INTENT(IN) :: beta(0:)
    !! recurrence coefficients `beta`, indexed from 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: y0
    !! value of `p_0`, default 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: ym1
    !! value of `p_{-1}`, default 0
    REAL(DFP), INTENT(IN) :: c(0:)
    !! series coefficients, indexed from degree 0
    REAL(DFP) :: ans(SIZE(x))
    !! series value at each point
  END FUNCTION Clenshaw_2
END INTERFACE Clenshaw

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Sums a Chebyshev series at one point.
!
! Evaluates a series of Chebyshev polynomials of the first kind at the
! point `x`. The coefficients `c` start at degree 0.
!
! @note
! The constant term is `c(0) / 2`, not `c(0)`.
! @endnote
!
! This is the scalar version of `Clenshaw` with two arguments.
! The generic name `ChebClenshaw` selects the same procedure.
!
! If `c` is empty, the series is empty and the function returns 0.
!
! Changes:
!   2026-12-08: An empty `c` gives 0. Before, it read out of bounds.
!
! Returns:
!   ans : REAL(DFP) - series value at `x`
!
! Formula:
!   $$ s(x) = \frac{c_0}{2} + \sum_{j=1}^{n} c_j T_j(x) $$
!
! Examples
!
! - [test 2](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_2.F90)
!   includes the scalar and array versions
! - [test 3](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_3.F90)
!   empty series
!
! See also: [[ChebClenshaw]]

INTERFACE Clenshaw
  MODULE PURE FUNCTION ChebClenshaw_1(x, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x
    !! point of evaluation
    REAL(DFP), INTENT(IN) :: c(0:)
    !! series coefficients, indexed from degree 0
    REAL(DFP) :: ans
    !! series value at `x`
  END FUNCTION ChebClenshaw_1
END INTERFACE Clenshaw

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Sums a Chebyshev series at several points.
!
! Evaluates a series of Chebyshev polynomials of the first kind at each
! point of `x`. The coefficients `c` start at degree 0.
!
! @note
! The constant term is `c(0) / 2`, not `c(0)`.
! @endnote
!
! This is the array version of `Clenshaw` with two arguments.
! The generic name `ChebClenshaw` selects the same procedure.
!
! If `c` is empty, the series is empty and the function returns zeros.
!
! Changes:
!   2026-12-08: An empty `c` gives zeros. Before, it read out of bounds.
!
! Returns:
!   ans : REAL(DFP) - series value at each point, size `SIZE(x)`
!
! Formula:
!   $$ s(x) = \frac{c_0}{2} + \sum_{j=1}^{n} c_j T_j(x) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/ChebClenshaw_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_2.F90)
!   includes the scalar and array versions
! - [test 3](|base|OrthogonalPolynomialUtility/examples/Clenshaw_test_3.F90)
!   empty series
!
! See also: [[ChebClenshaw]]

INTERFACE Clenshaw
  MODULE PURE FUNCTION ChebClenshaw_2(x, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    REAL(DFP), INTENT(IN) :: c(0:)
    !! series coefficients, indexed from degree 0
    REAL(DFP) :: ans(SIZE(x))
    !! series value at each point
  END FUNCTION ChebClenshaw_2
END INTERFACE Clenshaw

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Sums a Chebyshev series at one or several points.
!
! Evaluates a series of Chebyshev polynomials of the first kind at the
! point `x`, or at each point of `x`. The coefficients `c` start at
! degree 0.
!
! @note
! The constant term is `c(0) / 2`, not `c(0)`.
! @endnote
!
! The generic name `ChebClenshaw` has the scalar and the array version,
! like the generic name `Clenshaw` with two arguments.
!
! Changes:
!   2026-12-10: added the scalar version. Before, a scalar `x` worked
!   only with `Clenshaw`.
!
! Formula:
!   $$ s(x) = \frac{c_0}{2} + \sum_{j=1}^{n} c_j T_j(x) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/ChebClenshaw_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/ChebClenshaw_test_2.F90)
!   scalar `x`
!
! See also: [[Clenshaw]]

INTERFACE ChebClenshaw
  MODULE PROCEDURE ChebClenshaw_1
  MODULE PROCEDURE ChebClenshaw_2
END INTERFACE ChebClenshaw

!----------------------------------------------------------------------------
!                                                             JacobiMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Builds the symmetric Jacobi matrix of a three-term recurrence.
!
! Computes the diagonal `D` and the off diagonal `E` of the Jacobi matrix
! from the monic recurrence coefficients `alphaCoeff` and `betaCoeff`.
! The matrix is `n` by `n`, where `n` is `SIZE(alphaCoeff)`.
!
! The diagonal is a copy of `alphaCoeff`. The off diagonal holds the square
! roots of `betaCoeff(1:n-1)`. The value `betaCoeff(0)` is not used.
!
! Formula:
!   $$ D_i = \alpha_{i-1}, \quad E_i = \sqrt{\beta_i} $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/JacobiMatrix_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/JacobiMatrix_test_2.F90)

INTERFACE JacobiMatrix
  MODULE PURE SUBROUTINE JacobiMatrix_1(alphaCoeff, betaCoeff, D, E)
    REAL(DFP), INTENT(IN) :: alphaCoeff(0:)
    !! diagonal coefficients, `n` entries from index 0 to `n - 1`
    REAL(DFP), INTENT(IN) :: betaCoeff(0:)
    !! off diagonal coefficients, `n` entries from index 0 to `n - 1`
    REAL(DFP), INTENT(OUT) :: D(:)
    !! diagonal, size at least `n`, entries 1 to `n` are set
    REAL(DFP), INTENT(OUT) :: E(:)
    !! off diagonal, size at least `n - 1`, entries 1 to `n - 1` are set
  END SUBROUTINE JacobiMatrix_1
END INTERFACE JacobiMatrix

!----------------------------------------------------------------------------
!                                                           EvalAllOrthopol
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the values of all basis functions of a family.
!
! Evaluates the basis functions of degree 0 to `n` at the points `x`.
! Row `i` is for point `x(i)`. Column `j` is for the function of degree
! `j - 1`.
!
! `orthopol` selects the family. It is a component of `poly`, which is
! `TypePolynomialOpt` from `BaseType`. The families are `Monomial`,
! `Legendre`, `Chebyshev`, `Jacobi`, `Ultraspherical`, `Lobatto` and
! `UnscaledLobatto`.
!
! @note
! `Jacobi` needs `alpha` and `beta`. `Ultraspherical` needs `lambda`.
! For the Lobatto families, columns 1 and 2 hold two linear functions.
! @endnote
!
! @warning
! For any other value of `orthopol`, the function returns zeros. It also
! returns zeros for `Jacobi` without `alpha` or `beta`, and for
! `Ultraspherical` without `lambda`. It prints no message.
! @endwarning
!
! For `n < 0`, the result has no columns.
!
! Changes:
!   2026-12-08: An unknown family or a missing parameter gives zeros.
!   Before, it gave undefined values or a crash.
!   2026-12-08: `Monomial` with `n < 0` gives an empty result. Before,
!   it wrote out of bounds.
!
! Returns:
!   ans : REAL(DFP) - values, size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$ ans_{ij} = \phi_{j-1}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_2.F90)
!   all families except `Jacobi`
! - [test 3](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_3.F90)
!   `Jacobi`
! - [test 4](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_4.F90)
!   unknown family and missing parameters
! - [test 5](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_5.F90)
!   `Monomial` with `n < 0`
!
! See also: [[EvalAllOrthopol_]], [[GradientEvalAllOrthopol]]

INTERFACE
  MODULE PURE FUNCTION EvalAllOrthopol(n, x, orthopol, alpha, beta, &
                                       lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    INTEGER(I4B), INTENT(IN) :: orthopol
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! values, one row per point, one column per degree 0 to n
  END FUNCTION EvalAllOrthopol
END INTERFACE

!----------------------------------------------------------------------------
!                                                           EvalAllOrthopol_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Computes all basis functions of a family in a given array.
!
! Evaluates the basis functions of degree 0 to `n` at the points `x`.
! The values go into the leading block `ans(1:nrow, 1:ncol)`. Row `i` is
! for point `x(i)`. Column `j` is for the function of degree `j - 1`.
!
! This routine does not allocate. The caller sets the size of `ans`.
! Other entries of `ans` stay unchanged.
!
! `orthopol` selects the family. It is a component of `poly`, which is
! `TypePolynomialOpt` from `BaseType`. The families are `Monomial`,
! `Legendre`, `Chebyshev`, `Jacobi`, `Ultraspherical`, `Lobatto` and
! `UnscaledLobatto`.
!
! @note
! `Jacobi` needs `alpha` and `beta`. `Ultraspherical` needs `lambda`.
! For the Lobatto families, columns 1 and 2 hold two linear functions.
! @endnote
!
! @warning
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! For any other value of `orthopol`, the routine sets `nrow` and `ncol`
! to 0 and does not change `ans`. It does the same for `Jacobi` without
! `alpha` or `beta`, and for `Ultraspherical` without `lambda`. It
! prints no message.
! @endwarning
!
! For `n < 0`, every family sets `nrow` and `ncol` to 0 and does not
! change `ans`.
!
! Changes:
!   2026-12-08: An unknown family or a missing parameter sets `nrow` and
!   `ncol` to 0. Before, they were undefined or the routine crashed.
!   2026-12-08: `Monomial` with `n < 0` sets `nrow` and `ncol` to 0.
!   Before, it wrote out of bounds.
!
! Formula:
!   $$ ans_{ij} = \phi_{j-1}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol__test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_2.F90)
!   checks `nrow`, `ncol` and the unused part of a larger `ans`
! - [test 4](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_4.F90)
!   unknown family and missing parameters give `nrow = ncol = 0`
! - [test 5](|base|OrthogonalPolynomialUtility/examples/EvalAllOrthopol_test_5.F90)
!   `Monomial` with `n < 0` gives `nrow = ncol = 0`
!
! See also: [[EvalAllOrthopol]]

INTERFACE
  MODULE PURE SUBROUTINE EvalAllOrthopol_(n, x, orthopol, alpha, beta, &
                                          lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    INTEGER(I4B), INTENT(IN) :: orthopol
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values, size at least `SIZE(x)` by `n + 1`
    !! only `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows set, equal to `SIZE(x)`
    !! `ncol` is the number of columns set, equal to `n + 1`
  END SUBROUTINE EvalAllOrthopol_
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GradientEvalAllOrthopol
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the derivatives of all basis functions of a family.
!
! Evaluates the first derivative of the basis functions of degree 0 to `n`
! at the points `x`. Row `i` is for point `x(i)`. Column `j` is for the
! function of degree `j - 1`.
!
! `orthopol` selects the family. It is a component of `poly`, which is
! `TypePolynomialOpt` from `BaseType`. The families are `Monomial`,
! `Legendre`, `Chebyshev`, `Jacobi`, `Ultraspherical`, `Lobatto` and
! `UnscaledLobatto`.
!
! @note
! `Jacobi` needs `alpha` and `beta`. `Ultraspherical` needs `lambda`.
! For the Lobatto families, columns 1 and 2 hold two linear functions.
! @endnote
!
! @warning
! For any other value of `orthopol`, the function returns zeros. It also
! returns zeros for `Jacobi` without `alpha` or `beta`, and for
! `Ultraspherical` without `lambda`. It prints no message.
! @endwarning
!
! Changes:
!   2026-12-08: An unknown family or a missing parameter gives zeros.
!   Before, it gave undefined values or a crash.
!
! Returns:
!   ans : REAL(DFP) - derivatives, size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$ ans_{ij} = \frac{d \phi_{j-1}}{dx}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/GradientEvalAllOrthopol_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/GradientEvalAllOrthopol_test_2.F90)
! - [test 3](|base|OrthogonalPolynomialUtility/examples/GradientEvalAllOrthopol_test_3.F90)
!   unknown family and missing parameters
!
! See also: [[EvalAllOrthopol]]

INTERFACE
  MODULE PURE FUNCTION GradientEvalAllOrthopol(n, x, orthopol, alpha, &
                                               beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    INTEGER(I4B), INTENT(IN) :: orthopol
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! derivatives, one row per point, one column per degree 0 to n
  END FUNCTION GradientEvalAllOrthopol
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GradientEvalAllOrthopol_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Computes the derivatives of all basis functions of a family in an
!   array.
!
! Computes the first derivative of the basis functions of degree 0 to `n`
! at the points `x`. It writes the result into `ans`. Row `i` is for point
! `x(i)`. Column `j` is for the function of degree `j - 1`.
!
! The routine sets `nrow` and `ncol` to the size of the block it wrote.
! The rest of `ans` is not changed.
!
! `orthopol` selects the family. It is a component of `poly`, which is
! `TypePolynomialOpt` from `BaseType`. The families are `Monomial`,
! `Legendre`, `Chebyshev`, `Jacobi`, `Ultraspherical`, `Lobatto` and
! `UnscaledLobatto`.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! `Jacobi` needs `alpha` and `beta`. `Ultraspherical` needs `lambda`.
! For the Lobatto families, columns 1 and 2 hold two linear functions.
! @endnote
!
! @warning
! For any other value of `orthopol`, the routine sets `nrow` and `ncol`
! to 0 and does not change `ans`. It does the same for `Jacobi` without
! `alpha` or `beta`, and for `Ultraspherical` without `lambda`. It
! prints no message.
! @endwarning
!
! Changes:
!   2026-12-08: An unknown family or a missing parameter sets `nrow` and
!   `ncol` to 0. Before, they were undefined or the routine crashed.
!   2026-12-08: `Monomial` with `n < 0` sets `nrow` and `ncol` to 0,
!   as the other families do.
!
! Formula:
!   $$ ans_{ij} = \frac{d \phi_{j-1}}{dx}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/GradientEvalAllOrthopol__test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/GradientEvalAllOrthopol_test_2.F90)
!   checks `nrow`, `ncol` and the unused part of a larger `ans`
! - [test 3](|base|OrthogonalPolynomialUtility/examples/GradientEvalAllOrthopol_test_3.F90)
!   unknown family and missing parameters give `nrow = ncol = 0`
!
! See also: [[GradientEvalAllOrthopol]]

INTERFACE
  MODULE PURE SUBROUTINE GradientEvalAllOrthopol_(n, x, orthopol, ans, &
                                              nrow, ncol, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    INTEGER(I4B), INTENT(IN) :: orthopol
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! derivatives, `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is `SIZE(x)`, `ncol` is `n + 1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
  END SUBROUTINE GradientEvalAllOrthopol_
END INTERFACE

!----------------------------------------------------------------------------
!                                                          OrthogonalEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the values of all basis functions on an element.
!
! Evaluates the orthogonal basis functions of order `order` at the points
! `xij`. Row `i` is for point `i`. Column `j` is for basis function `j`.
!
! The element can be `Line`, `Triangle`, `Quadrangle`, `Tetrahedron` or
! `Hexahedron`. The function uses the topology of `elemType`, so names
! of higher order elements, such as `Line3` or `Triangle6`, also work.
! For any other topology, the function reports an error and returns an
! array of size 0 by 0.
!
! @note
! `basisType`, `alpha`, `beta` and `lambda` are not used for `Triangle`
! and `Tetrahedron`.
! @endnote
!
! For `Quadrangle` and `Hexahedron`, the function checks only the first
! letter of `domainName`, in any case. `"UNIT"` means the domain
! [0, 1] in each axis. The function maps the points to [-1, 1] first.
! Any other name means the biunit domain [-1, 1].
!
! Changes:
!   2026-12-08: `Quadrangle` and `Hexahedron` use `domainName`.
!   Before, they took every point as biunit.
!   2026-12-08: Names of higher order elements work. An unsupported
!   element gives an empty array. Before, both gave undefined values.
!
! Returns:
!   ans : REAL(DFP) - basis values, size `SIZE(xij, 2)` by number of
!   basis functions of the element
!
! Formula:
!   $$ ans_{ij} = \phi_j(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_2.F90)
! - [test 3](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_3.F90)
!   on the unit quadrangle and unit hexahedron
! - [test 4](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_4.F90)
! - [test 6](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_6.F90)
!   higher order element names and an unsupported element
!
! See also: [[OrthogonalEvalAll_]]

INTERFACE
  MODULE FUNCTION OrthogonalEvalAll(order, elemType, xij, domainName, &
                                   basisType, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order, `order >= 0`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Line` or `Triangle`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one point per column
    CHARACTER(*), INTENT(IN) :: domainName
    !! reference domain, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: basisType
    !! polynomial family, a value of `poly` from `BaseType`
    !! used for `Line`, `Quadrangle` and `Hexahedron`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! basis values, one row per point, one column per basis function
  END FUNCTION OrthogonalEvalAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                          OrthogonalEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Computes basis values on a reference element in an array.
!
! Computes the orthogonal basis functions of order `order` at the points
! `xij`. It writes the result into `ans`. Row `i` is for point `i`.
! Column `j` is for basis function `j`.
!
! The element can be `Line`, `Triangle`, `Quadrangle`, `Tetrahedron` or
! `Hexahedron`. The routine uses the topology of `elemType`, so names of
! higher order elements, such as `Line3` or `Triangle6`, also work.
! For any other topology, the routine reports an error. Then it sets
! `nrow` and `ncol` to 0 and does not change `ans`.
!
! The routine sets `nrow` and `ncol` to the size of the block it wrote.
!
! @note
! `ans` must be large enough for `nrow` rows and `ncol` columns. These are
! the number of points and the number of basis functions of the element.
! `basisType`, `alpha`, `beta` and `lambda` are not used for `Triangle`
! and `Tetrahedron`.
! @endnote
!
! For `Quadrangle` and `Hexahedron`, the routine checks only the first
! letter of `domainName`, in any case. `"UNIT"` means the domain
! [0, 1] in each axis. The routine maps the points to [-1, 1] first.
! Any other name means the biunit domain [-1, 1].
!
! Changes:
!   2026-12-08: `Quadrangle` and `Hexahedron` use `domainName`.
!   Before, they took every point as biunit.
!   2026-12-08: Names of higher order elements work. An unsupported
!   element sets `nrow` and `ncol` to 0. Before, they were undefined.
!
! Formula:
!   $$ ans_{ij} = \phi_j(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll__test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_2.F90)
!   checks `nrow`, `ncol` and the unused part of a larger `ans`
! - [test 5](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_5.F90)
!   unit quadrangle with `domainName="unit"`
! - [test 6](|base|OrthogonalPolynomialUtility/examples/OrthogonalEvalAll_test_6.F90)
!   `Quadrangle9` and an unsupported element
!
! See also: [[OrthogonalEvalAll]]

INTERFACE
  MODULE SUBROUTINE OrthogonalEvalAll_(order, elemType, xij, domainName, &
                              basisType, ans, nrow, ncol, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order, `order >= 0`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Line` or `Triangle`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one point per column
    CHARACTER(*), INTENT(IN) :: domainName
    !! reference domain, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: basisType
    !! polynomial family, a value of `poly` from `BaseType`
    !! used for `Line`, `Quadrangle` and `Hexahedron`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! basis values, `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! size of the block written to `ans`
    !! `nrow` is the number of points, `ncol` is the number of basis functions
  END SUBROUTINE OrthogonalEvalAll_
END INTERFACE

!----------------------------------------------------------------------------
!                                                   OrthogonalGradientEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the gradients of all basis functions on an element.
!
! Evaluates the gradient of the orthogonal basis functions of order
! `order` at the points `xij`. `ans(i, j, k)` is the derivative of basis
! function `j` along axis `k` at point `i`.
!
! The element can be `Line`, `Triangle`, `Quadrangle`, `Tetrahedron` or
! `Hexahedron`. The function uses the topology of `elemType`, so names
! of higher order elements, such as `Line3` or `Triangle6`, also work.
! For any other topology, the function reports an error and returns an
! array of size 0 by 0 by 0.
!
! @note
! `basisType`, `alpha`, `beta` and `lambda` are not used for `Triangle`
! and `Tetrahedron`.
! @endnote
!
! For `Quadrangle` and `Hexahedron`, the function checks only the first
! letter of `domainName`, in any case. `"UNIT"` means the domain
! [0, 1] in each axis. The function maps the points to [-1, 1] first.
! Then it multiplies the gradients by 2. Any other name means the
! biunit domain [-1, 1].
!
! @warning
! The function ignores `alpha`, `beta` and `lambda` for `Line`.
! Do not use the Jacobi and ultraspherical families there.
! @endwarning
!
! Changes:
!   2026-12-08: `Quadrangle` and `Hexahedron` use `domainName`.
!   Before, they took every point as biunit.
!   2026-12-08: Names of higher order elements work. An unsupported
!   element gives an empty array. Before, both gave undefined values.
!
! Returns:
!   ans : REAL(DFP) - gradients, size `SIZE(xij, 2)` by number of basis
!   functions by number of coordinate axes
!
! Formula:
!   $$ ans_{ijk} = \frac{\partial \phi_j}{\partial x_k}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_2.F90)
! - [test 3](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_3.F90)
!   on the unit quadrangle and unit hexahedron
! - [test 4](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_4.F90)
!   higher order element names and an unsupported element
!
! See also: [[OrthogonalGradientEvalAll_]]

INTERFACE
 MODULE FUNCTION OrthogonalGradientEvalAll(order, elemType, xij, domainName, &
                                   basisType, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order, `order >= 0`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Line` or `Triangle`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one point per column
    CHARACTER(*), INTENT(IN) :: domainName
    !! reference domain, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: basisType
    !! polynomial family, a value of `poly` from `BaseType`
    !! used for `Line`, `Quadrangle` and `Hexahedron`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! gradients, indexed by point, basis function and coordinate axis
  END FUNCTION OrthogonalGradientEvalAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                OrthogonalGradientEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Computes basis gradients on a reference element in an array.
!
! Computes the gradient of the orthogonal basis functions of order
! `order` at the points `xij`. It writes the result into `ans`.
! `ans(i, j, k)` is the derivative of basis function `j` along axis `k`
! at point `i`.
!
! The element can be `Line`, `Triangle`, `Quadrangle`, `Tetrahedron` or
! `Hexahedron`. The routine uses the topology of `elemType`, so names of
! higher order elements, such as `Line3` or `Triangle6`, also work.
! For any other topology, the routine reports an error. Then it sets
! `dim1`, `dim2` and `dim3` to 0 and does not change `ans`.
!
! The routine sets `dim1`, `dim2` and `dim3` to the size of the block it
! wrote.
!
! @note
! `ans` must be large enough for `dim1`, `dim2` and `dim3`. These are the
! number of points, the number of basis functions and the number of
! coordinate axes of the element.
! `basisType`, `alpha`, `beta` and `lambda` are not used for `Triangle`
! and `Tetrahedron`.
! @endnote
!
! For `Quadrangle` and `Hexahedron`, the routine checks only the first
! letter of `domainName`, in any case. `"UNIT"` means the domain
! [0, 1] in each axis. The routine maps the points to [-1, 1] first.
! Then it multiplies the gradients by 2. Any other name means the
! biunit domain [-1, 1].
!
! Changes:
!   2026-12-08: `Quadrangle` and `Hexahedron` use `domainName`.
!   Before, they took every point as biunit.
!   2026-12-08: Names of higher order elements work. An unsupported
!   element sets the dimensions to 0. Before, they were undefined.
!
! @warning
! The routine ignores `alpha`, `beta` and `lambda` for `Line`.
! Do not use the Jacobi and ultraspherical families there.
! @endwarning
!
! Formula:
!   $$ ans_{ijk} = \frac{\partial \phi_j}{\partial x_k}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll__test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_2.F90)
!   checks the dimensions and the unused part of a larger `ans`
! - [test 3](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_3.F90)
!   on the unit quadrangle and unit hexahedron
! - [test 4](|base|OrthogonalPolynomialUtility/examples/OrthogonalGradientEvalAll_test_4.F90)
!   an unsupported element sets the dimensions to 0
!
! See also: [[OrthogonalGradientEvalAll]]

INTERFACE
  MODULE SUBROUTINE OrthogonalGradientEvalAll_(order, elemType, xij, &
            domainName, basisType, ans, dim1, dim2, dim3, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order, `order >= 0`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Line` or `Triangle`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one point per column
    CHARACTER(*), INTENT(IN) :: domainName
    !! reference domain, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: basisType
    !! polynomial family, a value of `poly` from `BaseType`
    !! used for `Line`, `Quadrangle` and `Hexahedron`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradients, `ans(1:dim1, 1:dim2, 1:dim3)` is set
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! size of the block written to `ans`
    !! points, basis functions and coordinate axes
  END SUBROUTINE OrthogonalGradientEvalAll_
END INTERFACE

!----------------------------------------------------------------------------
!                                                    LaplacianEvalAllOrthopol
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the second derivatives of all basis functions of a family.
!
! Evaluates the second derivative of the basis functions of degree 0 to `n`
! at the points `x`. Row `i` is for point `x(i)`. Column `j` is for the
! function of degree `j - 1`.
!
! `orthopol` selects the family. It is a component of `poly`, which is
! `TypePolynomialOpt` from `BaseType`. The families are `Monomial`,
! `Legendre`, `Chebyshev`, `Jacobi`, `Ultraspherical`, `Lobatto` and
! `UnscaledLobatto`.
!
! @note
! `Jacobi` needs `alpha` and `beta`. `Ultraspherical` needs `lambda`.
! For the Lobatto families, columns 1 and 2 hold two linear functions.
! @endnote
!
! For any other value of `orthopol`, the function does not set `ans`.
!
! For an unknown family, the function returns zeros. It also returns
! zeros for `Jacobi` without `alpha` or `beta`, and for `Ultraspherical`
! without `lambda`. It prints no message.
!
! Changes:
!   2026-12-08: An unknown family or a missing parameter gives zeros.
!   Before, it gave undefined values or a crash.
!
! Returns:
!   ans : REAL(DFP) - second derivatives, size `SIZE(x)` by `n + 1`
!
! Formula:
!   $$ ans_{ij} = \frac{d^2 \phi_{j-1}}{dx^2}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol_test_2.F90)
! - [test 3](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol_test_3.F90)
!   unknown family and missing parameters
! - [test 4](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol_test_4.F90)
!   every polynomial family
!
! See also: [[LaplacianEvalAllOrthopol_]]

INTERFACE
  MODULE PURE FUNCTION LaplacianEvalAllOrthopol(n, x, orthopol, alpha, &
                                                beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    INTEGER(I4B), INTENT(IN) :: orthopol
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP) :: ans(SIZE(x), n + 1)
    !! second derivatives, one row per point, one column per degree 0 to n
  END FUNCTION LaplacianEvalAllOrthopol
END INTERFACE

!----------------------------------------------------------------------------
!                                                   LaplacianEvalAllOrthopol_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Computes the Laplacians of all basis functions of a family in an
!   array.
!
! Computes the second derivative of the basis functions of degree 0 to `n`
! at the points `x`. It writes the result into `ans`. Row `i` is for point
! `x(i)`. Column `j` is for the function of degree `j - 1`.
!
! The routine sets `nrow` and `ncol` to the size of the block it wrote.
! The rest of `ans` is not changed.
!
! `orthopol` selects the family. It is a component of `poly`, which is
! `TypePolynomialOpt` from `BaseType`. The families are `Monomial`,
! `Legendre`, `Chebyshev`, `Jacobi`, `Ultraspherical`, `Lobatto` and
! `UnscaledLobatto`.
!
! @note
! `ans` must have at least `SIZE(x)` rows and `n + 1` columns.
! `Jacobi` needs `alpha` and `beta`. `Ultraspherical` needs `lambda`.
! For the Lobatto families, columns 1 and 2 hold two linear functions.
! @endnote
!
! For an unknown family, the routine sets `nrow` and `ncol` to 0 and does
! not change `ans`. It does the same for `Jacobi` without `alpha` or
! `beta`, and for `Ultraspherical` without `lambda`. It prints no
! message.
!
! Changes:
!   2026-12-08: An unknown family or a missing parameter sets `nrow` and
!   `ncol` to 0. Before, they were undefined or the routine crashed.
!   2026-12-08: `Monomial` with `n < 0` sets `nrow` and `ncol` to 0,
!   as the other families do.
!
! Formula:
!   $$ ans_{ij} = \frac{d^2 \phi_{j-1}}{dx^2}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol__test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol_test_2.F90)
!   checks `nrow`, `ncol` and the unused part of a larger `ans`
! - [test 3](|base|OrthogonalPolynomialUtility/examples/LaplacianEvalAllOrthopol_test_3.F90)
!   unknown family and missing parameters give `nrow = ncol = 0`
!
! See also: [[LaplacianEvalAllOrthopol]]

INTERFACE
  MODULE PURE SUBROUTINE LaplacianEvalAllOrthopol_( &
    n, x, orthopol, ans, nrow, ncol, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: n
    !! highest degree, `n >= 0`
    REAL(DFP), INTENT(IN) :: x(:)
    !! points of evaluation
    INTEGER(I4B), INTENT(IN) :: orthopol
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Laplacians, `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is `SIZE(x)`, `ncol` is `n + 1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
  END SUBROUTINE LaplacianEvalAllOrthopol_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 OrthogonalLaplacianEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the Laplacians of all basis functions on an element.
!
! Evaluates the Laplacian of the orthogonal basis functions of order
! `order` at the points `xij`. Row `i` is for point `i`. Column `j` is
! for basis function `j`.
!
! The function works only for the `Line` topology, so `Line3` and other
! line names also work. For any other topology, it reports an error and
! returns an array of size 0 by 0.
!
! Changes:
!   2026-12-08: Names of higher order lines work. Another topology gives
!   an empty array. Before, both gave undefined values.
!
! @warning
! For `"UNIT"`, the second derivatives are too small by a factor 2.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - Laplacians, size `SIZE(xij, 2)` by `order + 1`
!
! Formula:
!   $$ ans_{ij} = \frac{d^2 \phi_j}{dx^2}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/OrthogonalLaplacianEvalAll_test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/OrthogonalLaplacianEvalAll_test_2.F90)
!   `Line3` and an unsupported element
!
! See also: [[OrthogonalLaplacianEvalAll_]]

INTERFACE
  MODULE FUNCTION OrthogonalLaplacianEvalAll( &
    order, elemType, xij, domainName, basisType, alpha, beta, lambda) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order, `order >= 0`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, only `Line` is supported
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one point per column
    CHARACTER(*), INTENT(IN) :: domainName
    !! reference domain, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: basisType
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Laplacians, one row per point, one column per basis function
  END FUNCTION OrthogonalLaplacianEvalAll
END INTERFACE

!----------------------------------------------------------------------------
!                                                OrthogonalLaplacianEvalAll_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Computes basis Laplacians on a reference element in an array.
!
! Computes the Laplacian of the orthogonal basis functions of order
! `order` at the points `xij`. It writes the result into `ans`.
! Row `i` is for point `i`. Column `j` is for basis function `j`.
!
! The routine sets `nrow` and `ncol` to the size of the block it wrote.
! The rest of `ans` is not changed.
!
! The routine works only for the `Line` topology, so `Line3` and other
! line names also work. For any other topology, it reports an error.
! Then it sets `nrow` and `ncol` to 0 and does not change `ans`.
!
! Changes:
!   2026-12-08: Names of higher order lines work. Another topology sets
!   `nrow` and `ncol` to 0. Before, they were undefined.
!
! @note
! `ans` must have at least `SIZE(xij, 2)` rows and `order + 1` columns.
! @endnote
!
! @warning
! For `"UNIT"`, the second derivatives are too small by a factor 2.
! @endwarning
!
! Formula:
!   $$ L_{ij} = \frac{d^2 \phi_j}{dx^2}(x_i) $$
!
! Examples
!
! - [test 1](|base|OrthogonalPolynomialUtility/examples/OrthogonalLaplacianEvalAll__test_1.F90)
! - [test 2](|base|OrthogonalPolynomialUtility/examples/OrthogonalLaplacianEvalAll_test_2.F90)
!   an unsupported element sets `nrow` and `ncol` to 0
!
! See also: [[OrthogonalLaplacianEvalAll]]

INTERFACE
  MODULE SUBROUTINE OrthogonalLaplacianEvalAll_( &
    order, elemType, xij, domainName, basisType, ans, nrow, ncol, &
    alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order, `order >= 0`
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, only `Line` is supported
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, one point per column
    CHARACTER(*), INTENT(IN) :: domainName
    !! reference domain, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: basisType
    !! polynomial family, a value of `poly` from `BaseType`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! first Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! second Jacobi parameter, needed for `poly%Jacobi`
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! parameter needed for `poly%Ultraspherical`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Laplacians, `ans(1:nrow, 1:ncol)` is set
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is the number of points, `ncol` is `order + 1`
  END SUBROUTINE OrthogonalLaplacianEvalAll_
END INTERFACE

END MODULE OrthogonalPolynomialUtility

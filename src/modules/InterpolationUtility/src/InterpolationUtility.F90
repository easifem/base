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
! summary: Vandermonde matrices and interpolation data of elements.
!
! This module builds the one dimensional monomial Vandermonde matrix.
! It also gives the number of degrees of freedom of an element and the
! name of its reference domain.
! For the element data, it calls the routine of the element topology.
!
! The public procedures are:
!
! - [[VandermondeMatrix]]
! - [[GetTotalDOF]]
! - [[GetTotalInDOF]]
! - [[RefElemDomain]]

MODULE InterpolationUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: VandermondeMatrix
PUBLIC :: GetTotalInDOF
PUBLIC :: GetTotalDOF
PUBLIC :: RefElemDomain

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Builds the one dimensional monomial Vandermonde matrix.
!
! Returns a matrix with one row for each point in `x`.
! Column `j+1` holds the power `x**j`, for `j = 0, 1, ..., order`.
! The first column is all ones.
!
! The function exists for `REAL32` and `REAL64` coordinates.
! The result has the same kind as `x`.
!
! A negative `order` gives a matrix without columns.
!
! Returns:
!   ans : REAL(REAL32) or REAL(REAL64), shape
!   `(SIZE(x), MAX(order + 1, 0))`
!
! Formula:
!   $$V_{i,j+1}=x_i^j,\quad 0\le j\le\mathrm{order}$$
!
! Examples
!
! - [test 1](|base|InterpolationUtility/examples/VandermondeMatrix_test_1.F90)
! - [test 2](|base|InterpolationUtility/examples/VandermondeMatrix_test_2.F90)
! - [test 3](|base|InterpolationUtility/examples/VandermondeMatrix_test_3.F90)

INTERFACE VandermondeMatrix
  MODULE PURE FUNCTION VandermondeMatrix_Real32(order, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! highest power of `x`; negative gives no columns
    REAL(REAL32), INTENT(IN) :: x(:)
    !! coordinates of the points
    REAL(REAL32) :: ans(SIZE(x), order + 1)
    !! Vandermonde matrix
  END FUNCTION VandermondeMatrix_Real32

  MODULE PURE FUNCTION VandermondeMatrix_Real64(order, x) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! highest power of `x`; negative gives no columns
    REAL(REAL64), INTENT(IN) :: x(:)
    !! coordinates of the points
    REAL(REAL64) :: ans(SIZE(x), order + 1)
    !! Vandermonde matrix
  END FUNCTION VandermondeMatrix_Real64
END INTERFACE VandermondeMatrix

!----------------------------------------------------------------------------
!                                                             GetTotalDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the total number of degrees of freedom of an element.
!
! The count depends on the topology of `elemType` and on `order`.
! It is the count of a full Lagrange basis of that order.
! `Triangle6` and `Triangle` give the same result for the same `order`.
!
! @note
! `baseContinuity` and `baseInterpolation` do not change the result.
! Serendipity, HDiv and HCurl bases also get the full Lagrange count.
! For example, a quadratic serendipity quadrangle gives 9, not 8.
! @endnote
!
! For a `Point` element the result is 1, as in `LagrangeDOF`.
! For an unsupported topology the result is -1.
!
! Returns:
!   ans : INTEGER(I4B) - total number of degrees of freedom
!
! Examples
!
! - [test 1](|base|InterpolationUtility/examples/GetTotalDOF_test_1.F90)
! - [test 2](|base|InterpolationUtility/examples/GetTotalDOF_test_2.F90)
! - [test 3](|base|InterpolationUtility/examples/GetTotalDOF_test_3.F90)
!
! See also: [[GetTotalInDOF]]

INTERFACE GetTotalDOF
  MODULE PURE FUNCTION GetTotalDOF1(elemType, order, baseContinuity, &
                                    baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Point`, `Line` or `Triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of interpolation
    CHARACTER(LEN=*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, for example `"H1"`; not used
    CHARACTER(LEN=*), INTENT(IN) :: baseInterpolation
    !! interpolation family, for example `"Lagrange"`; not used
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION GetTotalDOF1
END INTERFACE GetTotalDOF

!----------------------------------------------------------------------------
!                                                             GetTotalInDOF
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the number of interior degrees of freedom of an element.
!
! Interior degrees of freedom belong to the element itself.
! They are not shared with vertices, edges or faces.
! The count depends on the topology of `elemType` and on `order`.
! It is the count of a full Lagrange basis of that order.
!
! @note
! `baseContinuity` and `baseInterpolation` do not change the result.
! Serendipity, HDiv and HCurl bases also get the full Lagrange count.
! @endnote
!
! For a `Point` element the result is 0.
!
! For `order` less than 1 the result is 0 for every known element type.
!
! For an unknown element type the result is -1.
!
! Returns:
!   ans : INTEGER(I4B) - number of interior degrees of freedom
!
! Examples
!
! - [test 1](|base|InterpolationUtility/examples/GetTotalInDOF_test_1.F90)
! - [test 2](|base|InterpolationUtility/examples/GetTotalInDOF_test_2.F90)
! - [test 3](|base|InterpolationUtility/examples/GetTotalInDOF_test_3.F90)
! - [test 4](|base|InterpolationUtility/examples/GetTotalInDOF_test_4.F90)
!   order 0
!
! See also: [[GetTotalDOF]]

INTERFACE GetTotalInDOF
  MODULE PURE FUNCTION GetTotalInDOF1(elemType, order, baseContinuity, &
                                      baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Point`, `Line` or `Triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of interpolation
    CHARACTER(LEN=*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, for example `"H1"`; not used
    CHARACTER(LEN=*), INTENT(IN) :: baseInterpolation
    !! interpolation family, for example `"Lagrange"`; not used
    INTEGER(I4B) :: ans
    !! number of interior degrees of freedom
  END FUNCTION GetTotalInDOF1
END INTERFACE GetTotalInDOF

!----------------------------------------------------------------------------
!                                                           RefElemDomain
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the name of the reference domain of an element.
!
! Returns the name of the reference domain of the basis functions.
! The name is `"UNIT"` or `"BIUNIT"`.
!
! - `Line`, `Quadrangle`, `Hexahedron` and `Pyramid` give `"BIUNIT"`.
! - `Triangle` and `Tetrahedron` give `"UNIT"` for all bases: Lagrange,
!   Serendipity, Hermit, hierarchical and orthogonal.
! - `Prism` gives `"UNIT"` for Lagrange, Serendipity and Hermit bases. It
!   gives `"BIUNIT"` for hierarchical and orthogonal bases.
! - `Point` gives an empty string.
! - Unknown element types give an empty string.
!   They also print an error message.
!
! @note
! `Triangle`, `Tetrahedron` and `Prism` accept only the continuity
! `"H1"`.
! They read only the first four letters of the family name, and the
! case does not matter. So `"Hierarchy"`, `"Hierarchical"` and `"HIER"`
! are the same family. The recognised prefixes are `LAGR`, `SERE`,
! `HERM`, `HIER`, `HEIR` and `ORTH`.
! Other elements ignore the continuity and the family.
! @endnote
!
! @warning
! For `Triangle`, `Tetrahedron` and `Prism`, another continuity (`"DG"`,
! `"HDiv"`, `"HCurl"`) or family prints an error and gives an empty
! string.
! @endwarning
!
! Changes:
!   - 2026-12-14: `Prism` gives a name, like `Triangle`.
!   - 2026-12-22: `Triangle` and `Tetrahedron` give `"UNIT"` for
!     hierarchical and orthogonal bases too.
!   - 2026-12-22: `Pyramid` gives `"BIUNIT"`.
!
! Returns:
!   ans : TYPE(String) - name of the reference domain
!
! Examples
!
! - [test 1](|base|InterpolationUtility/examples/RefElemDomain_test_1.F90)
! - [test 2](|base|InterpolationUtility/examples/RefElemDomain_test_2.F90)
! - [test 3](|base|InterpolationUtility/examples/RefElemDomain_test_3.F90)
! - [test 4](|base|InterpolationUtility/examples/RefElemDomain_test_4.F90)

INTERFACE
  MODULE FUNCTION RefElemDomain(elemType, baseContinuity, baseInterpol) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Line` or `Triangle`
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, for example `"H1"`
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! basis family: `"Lagrange"`, `"Serendipity"`, `"Hierarchy"` or
    !! `"Orthogonal"`
    TYPE(String) :: ans
    !! name of the reference domain
  END FUNCTION RefElemDomain
END INTERFACE

END MODULE InterpolationUtility

! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-30
! summary: Index helpers for column-major (Fortran) arrays.
!
! This module provides the generic function `FortranIndex`.
! It converts the subscripts of an array element into its position in
! the flat storage. The array can be 2D, 3D or 4D.
! Fortran stores arrays in column-major order.
!
! Subscripts and extents are 1-based.
! The functions do not check that the subscripts lie within the extents.
!
! `Get1DIndexFortran` of `IntegerUtility` gives the same result. Use
! `FortranIndex` in new code.

MODULE IndexUtility
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: FortranIndex

!----------------------------------------------------------------------------
!                                                                FortranIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-30
! summary: Get the index of an element of a 2D Fortran array.
!
! Returns the position of the element `(ii, jj)` of a 2D array in its
! flat storage. The array has shape `(nrow, ncol)`.
! The first subscript varies fastest.
!
! @note
! Subscripts and extents are 1-based. The function does not check
! that the subscripts lie within the extents.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - position of `a(ii, jj)` in `RESHAPE(a, [n])`
!
! Formula:
!   $$\mathrm{ans} = ii + (jj - 1)\, nrow$$
!
! Examples
!
! - [test 1](|base|IndexUtility/examples/FortranIndex_test_1.F90)
!
! See also: [[FortranIndex2]], [[FortranIndex3]]

INTERFACE
  MODULE PURE FUNCTION FortranIndex1(ii, jj, nrow, ncol) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: ii, jj, nrow, ncol
    !! `ii` is the row subscript, `1 <= ii <= nrow`.
    !! `jj` is the column subscript, `1 <= jj <= ncol`.
    !! `nrow` is the number of rows.
    !! `ncol` is the number of columns. It does not affect the result.
    INTEGER(I4B) :: ans
    !! position of the element in the flat storage
  END FUNCTION FortranIndex1
END INTERFACE

INTERFACE FortranIndex
  MODULE PROCEDURE FortranIndex1
END INTERFACE FortranIndex

!----------------------------------------------------------------------------
!                                                                FortranIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-30
! summary: Get the index of an element of a 3D Fortran array.
!
! Returns the position of the element `(ii, jj, kk)` of a 3D array in
! its flat storage. The array has shape `(dim1, dim2, dim3)`.
! The first subscript varies fastest.
!
! @note
! Subscripts and extents are 1-based. The function does not check
! that the subscripts lie within the extents.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - position of `a(ii, jj, kk)` in `RESHAPE(a, [n])`
!
! Formula:
!   $$\mathrm{ans} = ii + (jj - 1)\, dim1
!   + (kk - 1)\, dim1\, dim2$$
!
! Examples
!
! - [test 2](|base|IndexUtility/examples/FortranIndex_test_2.F90)
!
! See also: [[FortranIndex1]], [[FortranIndex3]]

INTERFACE
  MODULE PURE FUNCTION FortranIndex2(ii, jj, kk, dim1, dim2, dim3) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: ii, jj, kk, dim1, dim2, dim3
    !! `ii`, `jj` and `kk` are the subscripts of the element.
    !! They satisfy `1 <= ii <= dim1`, `1 <= jj <= dim2` and
    !! `1 <= kk <= dim3`.
    !! `dim1`, `dim2` and `dim3` are the extents of the three dimensions.
    !! `dim3` does not affect the result.
    INTEGER(I4B) :: ans
    !! position of the element in the flat storage
  END FUNCTION FortranIndex2
END INTERFACE

INTERFACE FortranIndex
  MODULE PROCEDURE FortranIndex2
END INTERFACE FortranIndex

!----------------------------------------------------------------------------
!                                                               FortranIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-30
! summary: Get the index of an element of a 4D Fortran array.
!
! Returns the position of the element `(ii, jj, kk, ll)` of a 4D array
! in its flat storage. The array has shape `(dim1, dim2, dim3, dim4)`.
! The first subscript varies fastest.
!
! @note
! Subscripts and extents are 1-based. The function does not check
! that the subscripts lie within the extents.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - position of `a(ii, jj, kk, ll)` in
!         `RESHAPE(a, [n])`
!
! Formula:
!   $$\mathrm{ans} = ii + (jj - 1)\, dim1
!   + (kk - 1)\, dim1\, dim2
!   + (ll - 1)\, dim1\, dim2\, dim3$$
!
! Examples
!
! - [test 3](|base|IndexUtility/examples/FortranIndex_test_3.F90)
!
! See also: [[FortranIndex1]], [[FortranIndex2]]

INTERFACE
  MODULE PURE FUNCTION FortranIndex3(ii, jj, kk, ll, dim1, dim2, dim3, &
                                     dim4) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: ii, jj, kk, ll, dim1, dim2, dim3, dim4
    !! `ii`, `jj`, `kk` and `ll` are the subscripts of the element.
    !! They satisfy `1 <= ii <= dim1`, `1 <= jj <= dim2`,
    !! `1 <= kk <= dim3` and `1 <= ll <= dim4`.
    !! `dim1` to `dim4` are the extents of the four dimensions.
    !! `dim4` does not affect the result.
    INTEGER(I4B) :: ans
    !! position of the element in the flat storage
  END FUNCTION FortranIndex3
END INTERFACE

INTERFACE FortranIndex
  MODULE PROCEDURE FortranIndex3
END INTERFACE FortranIndex

END MODULE IndexUtility

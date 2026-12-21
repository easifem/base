! This program is a part of EASIFEM library
! Copyright (C) 2020-2026 Vikas Sharma, Ph.D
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
!
! Derived from ARPACK, Copyright (c) 1996-2008 Rice University.
! Developed by D.C. Sorensen, R.B. Lehoucq, C. Yang, and K. Maschhoff.
! See src/modules/Arnoldi/LICENSE for the ARPACK (BSD) license.

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Sorting of Ritz values

MODULE RitzSortUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
IMPLICIT NONE
PRIVATE

PUBLIC :: SortRitz
PUBLIC :: SortRitzComplex
PUBLIC :: SortRitzVectors

!----------------------------------------------------------------------------
!                                                                   SortRitz
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Sort a real vector and carry a second vector along
!
! Sorts `x1` in the order given by `which`.
! If `x2` is present, its entries move together with those of `x1`.
!
! The order puts the wanted values at the end of `x1`. For example,
! `"LM"` asks for the largest magnitude, so `x1` is sorted into increasing
! magnitude.
!
! This is the ARPACK routine `dsortr` and `ssortr`. It uses the same shell
! sort, so equal values end in the same positions as in ARPACK.
!
! @note
! If `which` is not one of the four listed values, the routine changes
! nothing. ARPACK does the same.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/SortRitz_test_1.F90)
!
! See also: [[SortRitzVectors]]

INTERFACE SortRitz
  MODULE PURE SUBROUTINE SortRitz1(which, x1, x2)
    CHARACTER(*), INTENT(IN) :: which
    !! `"LM"`: sort into increasing magnitude
    !! `"SM"`: sort into decreasing magnitude
    !! `"LA"`: sort into increasing algebraic value
    !! `"SA"`: sort into decreasing algebraic value
    REAL(DFP), INTENT(INOUT) :: x1(:)
    !! values to sort
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: x2(:)
    !! values that move together with `x1`
    !! the size should be at least `SIZE(x1)`
  END SUBROUTINE SortRitz1
END INTERFACE SortRitz

!----------------------------------------------------------------------------
!                                                            SortRitzVectors
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Sort a real vector and carry the columns of a matrix along
!
! Sorts `x` in the order given by `which`.
! Column `ii` of `vec` moves together with `x(ii)`.
! Use it to sort Ritz values together with their vectors.
!
! The order is the same as in [[SortRitz]].
!
! This is the ARPACK routine `dsesrt` and `ssesrt`. Equal values end in the
! same positions as in ARPACK.
!
! @note
! If `which` is not one of the four listed values, the routine changes
! nothing. ARPACK does the same.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/SortRitzVectors_test_1.F90)
!
! See also: [[SortRitz]]

INTERFACE SortRitzVectors
  MODULE PURE SUBROUTINE SortRitzVectors1(which, x, vec)
    CHARACTER(*), INTENT(IN) :: which
    !! `"LM"`: sort into increasing magnitude
    !! `"SM"`: sort into decreasing magnitude
    !! `"LA"`: sort into increasing algebraic value
    !! `"SA"`: sort into decreasing algebraic value
    REAL(DFP), INTENT(INOUT) :: x(:)
    !! values to sort
    REAL(DFP), INTENT(INOUT) :: vec(:, :)
    !! matrix whose columns move together with `x`
    !! the number of columns should be at least `SIZE(x)`
  END SUBROUTINE SortRitzVectors1
END INTERFACE SortRitzVectors

!----------------------------------------------------------------------------
!                                                            SortRitzComplex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Sort complex values and carry a second vector along
!
! Sorts complex values that are stored as real and imaginary parts.
! The entries of `y` move together with them.
!
! The order puts the wanted values at the end, as in [[SortRitz]].
! Both members of a conjugate pair compare equal in every order. So the pair
! stays together if it is together on entry.
!
! This is the ARPACK routine `dsortc` and `ssortc`. Equal values end in the
! same positions as in ARPACK.
!
! @note
! If `which` is not one of the six listed values, the routine changes
! nothing. ARPACK does the same.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/SortRitzComplex_test_1.F90)
!
! See also: [[SortRitz]]

INTERFACE SortRitzComplex
  MODULE PURE SUBROUTINE SortRitzComplex1(which, xr, xi, y)
    CHARACTER(*), INTENT(IN) :: which
    !! `"LM"`, `"SM"`: sort into increasing, decreasing magnitude
    !! `"LR"`, `"SR"`: sort into increasing, decreasing real part
    !! `"LI"`, `"SI"`: sort into increasing, decreasing `ABS(xi)`
    REAL(DFP), INTENT(INOUT) :: xr(:)
    !! real parts of the values to sort
    REAL(DFP), INTENT(INOUT) :: xi(:)
    !! imaginary parts, the size should be at least `SIZE(xr)`
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! values that move along, the size should be at least `SIZE(xr)`
  END SUBROUTINE SortRitzComplex1
END INTERFACE SortRitzComplex

!----------------------------------------------------------------------------
!                                                            SortRitzComplex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Sort a complex vector and carry a second vector along
!
! Sorts `x` in the order given by `which`.
! The entries of `y` move together with those of `x`.
!
! This is the ARPACK routine `zsortc` and `csortc`.
!
! @note
! Here `"LI"` and `"SI"` compare the imaginary part with its sign. For values
! stored as real and imaginary parts, they compare its magnitude. ARPACK has
! the same difference.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/SortRitzComplex_test_1.F90)
!
! See also: [[SortRitz]]

INTERFACE SortRitzComplex
  MODULE PURE SUBROUTINE SortRitzComplex2(which, x, y)
    CHARACTER(*), INTENT(IN) :: which
    !! `"LM"`, `"SM"`: sort into increasing, decreasing magnitude
    !! `"LR"`, `"SR"`: sort into increasing, decreasing real part
    !! `"LI"`, `"SI"`: sort into increasing, decreasing imaginary part
    COMPLEX(DFPC), INTENT(INOUT) :: x(:)
    !! values to sort
    COMPLEX(DFPC), INTENT(INOUT) :: y(:)
    !! values that move along, the size should be at least `SIZE(x)`
  END SUBROUTINE SortRitzComplex2
END INTERFACE SortRitzComplex

END MODULE RitzSortUtility

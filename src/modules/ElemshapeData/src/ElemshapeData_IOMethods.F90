! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
! date: 2021-03-04
! summary: Input and output methods of ElemShapeData_
!
! Display element shape data, or encode it as markdown.

MODULE ElemshapeData_IOMethods
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: STElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE

PRIVATE

PUBLIC :: Display
PUBLIC :: ElemshapeData_MdEncode
PUBLIC :: MdEncode

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Display the content of ElemShapeData_
!
! Writes the sizes of `obj`, then one block per integration point.
!
! 1. The title has `msg`, `nsd`, `xidim` and the number of nodes and
!    integration points.
! 2. A line lists the arrays that are not allocated, if any.
! 3. Each block starts with the values at the point: the coordinates `x`,
!    `ws`, `js`, `thickness`, `normal` and `jacobian`.
! 4. A table follows with one row per node. Its columns are `N`, `dNdXi`,
!    `dNdXt` and `NLaplacian`. The last row has the sum over all nodes.
!
! If `obj` is an `STElemShapeData_`, the time data `jt`, `wt`, `T` and
! `dTdTheta` come before the first block. Each block then ends with a
! table of `dNTdt` and `dNTdXt`.
!
! On a terminal with colors, the tables are cards, as in
! [[Display_Method:Display]]. Files and pipes get plain text.
!
! @note
! On `stdout` and `stderr`, it shows the first and the last integration
! point. A table with more than 8 nodes shows its first 4 and last 4
! nodes. Set `full` to `.TRUE.` to show everything.
! Any other unit gets everything.
! @endnote
!
! Changes:
!   - 2026-12-17: one block per integration point, argument `full`
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/Display_test_1.F90)
! - [test 3](|base|ElemshapeData/examples/Display_test_3.F90)
!   arrays that are not allocated, and the number of time nodes
! - [test 4](|base|ElemshapeData/examples/Display_test_4.F90)
!   plain text, cards and hidden points
! - [test 5](|base|ElemshapeData/examples/Display_test_5.F90)
!   arrays larger than the stored data
!
! See also: [[elemsd_display_2]]

INTERFACE Display
  MODULE SUBROUTINE elemsd_display_1(obj, msg, unitNo, full)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    CHARACTER(*), INTENT(IN) :: msg
    !! title
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! output unit; default is the unit of the current display profile
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
    !! if `.TRUE.`, shows every point and node; default is `.FALSE.`
  END SUBROUTINE elemsd_display_1
END INTERFACE Display

!----------------------------------------------------------------------------
!                                              ElemshapeData_MdEncode@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Markdown encoding of ElemShapeData_
!
! Returns the content of `obj` as markdown text.
!
! - `N`, `NLaplacian`, `js`, `ws`, `thickness`, `coord` and `normal`
!   each get one table.
! - `dNdXi`, `dNdXt` and `jacobian` get one table per quadrature
!   point.
!
! An array that is not allocated appears as `Not ALLOCATED`.
!
! The space-time data of an `STElemShapeData_` is not encoded.
!
! Examples
!
! - [test 1](|base|ElemshapeData/examples/MdEncode_test_1.F90)
! - [test 2](|base|ElemshapeData/examples/MdEncode_test_2.F90)
! table titles and `Not ALLOCATED` messages
! - [test 3](|base|ElemshapeData/examples/MdEncode_test_3.F90)
! `ws`, `coord` and `NLaplacian` tables
! - [test 5](|base|ElemshapeData/examples/Display_test_5.F90)
! arrays larger than the stored data

INTERFACE MdEncode
  MODULE FUNCTION ElemshapeData_MdEncode(obj) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: obj
    !! element shape data
    TYPE(String) :: ans
    !! encoded text
  END FUNCTION ElemshapeData_MdEncode
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-04
! summary: Display the content of space-time shape data
!
! Displays every element of `obj`, one time point after the other.
! It writes each element like [[elemsd_display_1]] does, including
! the time data.
! The title of element `ii` is `msg` followed by `(ii): `.
!
! Changes:
!   - 2026-12-17: argument `full`
!
! Examples
!
! - [test 2](|base|ElemshapeData/examples/Display_test_2.F90)
!
! See also: [[elemsd_display_1]]

INTERFACE Display
  MODULE SUBROUTINE elemsd_display_2(obj, msg, unitNo, full)
    CLASS(STElemshapeData_), INTENT(IN) :: obj(:)
    !! space-time shape data at each time point
    CHARACTER(*), INTENT(IN) :: msg
    !! title
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! output unit; default is the unit of the current display profile
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
    !! if `.TRUE.`, shows every point and node; default is `.FALSE.`
  END SUBROUTINE elemsd_display_2
END INTERFACE Display

END MODULE ElemshapeData_IOMethods

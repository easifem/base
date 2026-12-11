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
! date: 2026-11-26
! summary: Constructors for the [[IndexValue_]] data type

MODULE IndexValue_Method
USE BaseType, ONLY: IndexValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: IndexValue

!----------------------------------------------------------------------------
!                                                    IndexValue@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Builds one [[IndexValue_]] from an index and a value
!
! Returns an `IndexValue_` with `obj%indx = Indx` and `obj%val = Val`.
! Call it through the generic name `IndexValue`.
!
! Examples
!
! - [test 1](|base|IndexValue/examples/IndexValue_test_1.F90)
!
! See also: [[IndexValue_Method:obj_IndexValue2]],
! [[IndexValue_Method:obj_IndexValue3]]

INTERFACE
  MODULE PURE FUNCTION obj_IndexValue1(Indx, Val) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: Indx
    !! index
    REAL(DFP), INTENT(IN) :: Val
    !! value
    TYPE(IndexValue_) :: obj
    !! the new `IndexValue_`
  END FUNCTION obj_IndexValue1
END INTERFACE

!----------------------------------------------------------------------------
!                                                    IndexValue@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Builds an array of [[IndexValue_]] from indices and values
!
! Returns an array with `SIZE(Indx)` entries. Entry `i` has
! `indx = Indx(i)` and `val = Val(i)`.
!
! @note
! `Val` must have at least `SIZE(Indx)` entries. If it has fewer, a debug
! build stops with `ERROR STOP`. A release build does not check this.
! The routine ignores extra entries of `Val`.
! @endnote
!
! Changes:
!   - 2026-12-11: Debug builds check the size of `Val`
!
! Examples
!
! - [test 2](|base|IndexValue/examples/IndexValue_test_2.F90)
! - [test 4](|base|IndexValue/examples/IndexValue_test_4.F90)
!   when `Val` is shorter or longer than `Indx`
!
! See also: [[IndexValue_Method:obj_IndexValue1]],
! [[IndexValue_Method:obj_IndexValue3]]

INTERFACE
  MODULE PURE FUNCTION obj_IndexValue2(Indx, Val) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: Indx(:)
    !! indices
    REAL(DFP), INTENT(IN) :: Val(:)
    !! values, one for each index
    TYPE(IndexValue_), ALLOCATABLE :: obj(:)
    !! new array of size `SIZE(Indx)`
  END FUNCTION obj_IndexValue2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    IndexValue@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Builds an array of [[IndexValue_]] with one shared value
!
! Returns an array with `SIZE(Indx)` entries. Entry `i` has
! `indx = Indx(i)`. Every entry has `val = Val`.
!
! Examples
!
! - [test 3](|base|IndexValue/examples/IndexValue_test_3.F90)
!
! See also: [[IndexValue_Method:obj_IndexValue1]],
! [[IndexValue_Method:obj_IndexValue2]]

INTERFACE
  MODULE PURE FUNCTION obj_IndexValue3(Indx, Val) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: Indx(:)
    !! indices
    REAL(DFP), INTENT(IN) :: Val
    !! value given to every entry
    TYPE(IndexValue_), ALLOCATABLE :: obj(:)
    !! new array of size `SIZE(Indx)`
  END FUNCTION obj_IndexValue3
END INTERFACE

!----------------------------------------------------------------------------
!                                                    IndexValue@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Generic constructor of [[IndexValue_]]
!
! Builds an `IndexValue_` or an array of them. The arguments are
! `Indx` and `Val`. The argument ranks select the form.
!
! - Scalar `Indx`, scalar `Val`: one `IndexValue_`
!   ([[IndexValue_Method:obj_IndexValue1]]).
! - Array `Indx`, array `Val`: an array, one entry per pair
!   ([[IndexValue_Method:obj_IndexValue2]]).
! - Array `Indx`, scalar `Val`: an array, all with the same value
!   ([[IndexValue_Method:obj_IndexValue3]]).
!
! Examples
!
! - [test 1](|base|IndexValue/examples/IndexValue_test_1.F90)
! - [test 2](|base|IndexValue/examples/IndexValue_test_2.F90)
! - [test 3](|base|IndexValue/examples/IndexValue_test_3.F90)
! - [test 4](|base|IndexValue/examples/IndexValue_test_4.F90)

INTERFACE IndexValue
  MODULE PROCEDURE obj_IndexValue1, obj_IndexValue2, obj_IndexValue3
END INTERFACE IndexValue

END MODULE IndexValue_Method

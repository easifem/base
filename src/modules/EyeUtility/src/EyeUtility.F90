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
! date: 2023-06-26
! summary: Routines for creating an identity matrix.
!
! This module provides the generic function `Eye`. It returns an identity
! matrix of integers or reals.
!
! - `Eye(m, DataType)` returns an `m x m` identity matrix.
! - `Eye(m)` returns an `m x m` identity matrix of `REAL(DFP)`.
!
! In the first form, the kind of `DataType` sets the kind of the result.
! The value of `DataType` is not used.
! The kind can be `Int8`, `Int16`, `Int32`, `Int64`, `Real32` or `Real64`.
! The kind `Int128` is also available when `USE_Int128` is defined.
!
! Formula:
!   $$I_{ij} = \delta_{ij} = \begin{cases} 1 & i = j \\
!   0 & i \ne j \end{cases}, \qquad 1 \le i, j \le m$$

MODULE EyeUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64

#ifdef USE_Int128
USE GlobalData, ONLY: INT128
#endif

IMPLICIT NONE

PRIVATE
PUBLIC :: Eye

!----------------------------------------------------------------------------
!                                                                Eye@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Return an identity matrix of integers.
!
! Returns an `m x m` identity matrix of integers.
! The diagonal is 1 and all other entries are 0.
!
! The kind of `DataType` sets the kind of the result.
! The value of `DataType` is not used, so `1_Int32` is a common choice.
!
! - `int_eye_1` returns `INTEGER(INT8)`.
! - `int_eye_2` returns `INTEGER(INT16)`.
! - `int_eye_3` returns `INTEGER(INT32)`.
! - `int_eye_4` returns `INTEGER(INT64)`.
!
! @note
! If `m` is 0 or negative, the result has size 0.
! @endnote
!
! Returns:
!   ans : INTEGER, shape (m, m) - identity matrix
!
! Formula:
!   $$\mathrm{ans}_{ij} = \delta_{ij}, \qquad 1 \le i, j \le m$$
!
! Examples
!
! - [test 1](|base|EyeUtility/examples/Eye_test_1.F90)
! - [test 5](|base|EyeUtility/examples/Eye_test_5.F90)
!   shape, kind, keyword arguments and sizes 0 and below
!
! See also: [[real_eye_1]], [[real_eye_2]]

INTERFACE Eye
  MODULE PURE FUNCTION int_eye_1(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    INTEGER(INT8), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
    INTEGER(INT8) :: ans(m, m)
    !! identity matrix
  END FUNCTION int_eye_1

  MODULE PURE FUNCTION int_eye_2(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    INTEGER(INT16), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
    INTEGER(INT16) :: ans(m, m)
    !! identity matrix
  END FUNCTION int_eye_2

  MODULE PURE FUNCTION int_eye_3(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    INTEGER(INT32), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
    INTEGER(INT32) :: ans(m, m)
    !! identity matrix
  END FUNCTION int_eye_3

  MODULE PURE FUNCTION int_eye_4(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    INTEGER(INT64), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
    INTEGER(INT64) :: ans(m, m)
    !! identity matrix
  END FUNCTION int_eye_4
END INTERFACE Eye

#ifdef USE_Int128

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Return an identity matrix of Int128 integers.
!
! Returns an `m x m` identity matrix of kind `Int128`.
! It works like `int_eye_1` to `int_eye_4`.
!
! @note
! This routine exists only when `USE_Int128` is defined.
! @endnote
!
! Returns:
!   ans : INTEGER(Int128), shape (m, m) - identity matrix
!
! Formula:
!   $$\mathrm{ans}_{ij} = \delta_{ij}, \qquad 1 \le i, j \le m$$
!
! See also: [[int_eye_3]]

INTERFACE Eye
  MODULE PURE FUNCTION int_eye_5(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    INTEGER(Int128), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
    INTEGER(Int128) :: ans(m, m)
    !! identity matrix
  END FUNCTION int_eye_5
END INTERFACE Eye
#endif

!----------------------------------------------------------------------------
!                                                                Eye@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Return an identity matrix of Real64 numbers.
!
! Returns an `m x m` identity matrix of `REAL(REAL64)`.
! The diagonal is 1 and all other entries are 0.
!
! The kind of `DataType` sets the kind of the result.
! The value of `DataType` is not used.
! `REAL64` is usually the same kind as `DFP`.
!
! @note
! If `m` is 0 or negative, the result has size 0.
! @endnote
!
! Returns:
!   ans : REAL(REAL64), shape (m, m) - identity matrix
!
! Formula:
!   $$\mathrm{ans}_{ij} = \delta_{ij}, \qquad 1 \le i, j \le m$$
!
! Examples
!
! - [test 3](|base|EyeUtility/examples/Eye_test_3.F90)
! - [test 5](|base|EyeUtility/examples/Eye_test_5.F90)
!   shape, kind, keyword arguments and sizes 0 and below
!
! See also: [[real_eye_2]], [[real_eye_3]]

INTERFACE Eye
  MODULE PURE FUNCTION real_eye_1(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    REAL(REAL64) :: ans(m, m)
    !! identity matrix
    REAL(REAL64), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
  END FUNCTION real_eye_1
END INTERFACE Eye

!----------------------------------------------------------------------------
!                                                                Eye@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Return an identity matrix of default real numbers.
!
! Returns an `m x m` identity matrix of `REAL(DFP)`.
! The diagonal is 1 and all other entries are 0.
!
! This form has no `DataType` argument.
! It is the shortest way to get a real identity matrix.
!
! @note
! If `m` is 0 or negative, the result has size 0.
! @endnote
!
! Returns:
!   ans : REAL(DFP), shape (m, m) - identity matrix
!
! Formula:
!   $$\mathrm{ans}_{ij} = \delta_{ij}, \qquad 1 \le i, j \le m$$
!
! Examples
!
! - [test 2](|base|EyeUtility/examples/Eye_test_2.F90)
! - [test 4](|base|EyeUtility/examples/Eye_test_4.F90)
!   as a matrix product factor and with sizes 1 and 0
! - [test 5](|base|EyeUtility/examples/Eye_test_5.F90)
!   shape, kind, keyword arguments and sizes 0 and below
!
! See also: [[real_eye_1]]

INTERFACE Eye
  MODULE PURE FUNCTION real_eye_2(m) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    REAL(DFP) :: ans(m, m)
    !! identity matrix
  END FUNCTION real_eye_2
END INTERFACE Eye

!----------------------------------------------------------------------------
!                                                                Eye@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Return an identity matrix of Real32 numbers.
!
! Returns an `m x m` identity matrix of `REAL(REAL32)`.
! It works like `real_eye_1`.
! The value of `DataType` is not used. Only its kind matters.
!
! Returns:
!   ans : REAL(REAL32), shape (m, m) - identity matrix
!
! Formula:
!   $$\mathrm{ans}_{ij} = \delta_{ij}, \qquad 1 \le i, j \le m$$
!
! See also: [[real_eye_1]]

INTERFACE Eye
  MODULE PURE FUNCTION real_eye_3(m, DataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    REAL(REAL32) :: ans(m, m)
    !! identity matrix
    REAL(REAL32), INTENT(IN) :: DataType
    !! scalar used only to select the kind, its value is ignored
  END FUNCTION real_eye_3
END INTERFACE Eye

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE EyeUtility

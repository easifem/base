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
! date: 2021-04-03
! summary: Returns an optional argument or its default value.
!
! This module provides the generic function `Input`.
! It helps a routine handle an optional dummy argument.
! `Input` returns `option` when it is present.
! Otherwise, it returns `default`.
!
! `Input` is available for these types.
!
! - Integer scalars, vectors and matrices of kind `INT8`, `INT16`,
!   `INT32` and `INT64`.
! - Real scalars, vectors and matrices of kind `REAL32` and `REAL64`.
! - Logical scalars, vectors and matrices of kind `LGT`.
! - Strings of type `CHARACTER(*)`.
!
! The result, `default` and `option` have the same type, kind and rank.
!
! Examples
!
! - [test 1](|base|Utility/examples/Input_test_1.F90)
! - [test 2](|base|Utility/examples/Input_test_2.F90)
! - [test 3](|base|Utility/examples/Input_test_3.F90)
! - [test 4](|base|Utility/examples/Input_test_4.F90)
! - [test 5](|base|Utility/examples/Input_test_5.F90)
! - [test 6](|base|Utility/examples/Input_test_6.F90)
! - [test 7](|base|Utility/examples/Input_test_7.F90)
! - [test 8](|base|Utility/examples/Input_test_8.F90)
! - [test 9](|base|Utility/examples/Input_test_9.F90)
! - [test 10](|base|Utility/examples/Input_test_10.F90)

MODULE InputUtility
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: Input

!----------------------------------------------------------------------------
!                                                               Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional integer scalar or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This version works for integer scalars of kind `INT8`, `INT16`,
! `INT32` and `INT64`. The result has the kind of `default`.
!
! Returns:
!   Ans : INTEGER - `option` or `default`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{option}, & \text{if option is present} \\
!     \mathrm{default}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Input_test_1.F90)
!
! See also: [[input_Real32]], [[input_logical]], [[input_String]]

INTERFACE Input
  MODULE PURE FUNCTION input_Int8(default, option) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: default
    !! value returned when `option` is absent
    INTEGER(INT8), OPTIONAL, INTENT(IN) :: option
    !! value returned when it is present
    INTEGER(INT8) :: Ans
    !! `option` or `default`
  END FUNCTION input_Int8

  MODULE PURE FUNCTION input_Int16(default, option) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: default
    !! value returned when `option` is absent
    INTEGER(INT16), OPTIONAL, INTENT(IN) :: option
    !! value returned when it is present
    INTEGER(INT16) :: Ans
    !! `option` or `default`
  END FUNCTION input_Int16

  MODULE PURE FUNCTION input_Int32(default, option) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: default
    !! value returned when `option` is absent
    INTEGER(INT32), OPTIONAL, INTENT(IN) :: option
    !! value returned when it is present
    INTEGER(INT32) :: Ans
    !! `option` or `default`
  END FUNCTION input_Int32

  MODULE PURE FUNCTION input_Int64(default, option) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: default
    !! value returned when `option` is absent
    INTEGER(INT64), OPTIONAL, INTENT(IN) :: option
    !! value returned when it is present
    INTEGER(INT64) :: Ans
    !! `option` or `default`
  END FUNCTION input_Int64
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                               Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional real scalar or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This version works for real scalars of kind `REAL32` and `REAL64`.
! The result has the kind of `default`.
!
! Returns:
!   ans : REAL - `option` or `default`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{option}, & \text{if option is present} \\
!     \mathrm{default}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 2](|base|Utility/examples/Input_test_2.F90)
!
! See also: [[input_Int32]], [[input_logical]], [[input_String]]

INTERFACE Input
  MODULE PURE FUNCTION input_Real32(default, option) RESULT(ans)
    REAL(REAL32), INTENT(in) :: default
    !! value returned when `option` is absent
    REAL(REAL32), OPTIONAL, INTENT(in) :: option
    !! value returned when it is present
    REAL(REAL32) :: ans
    !! `option` or `default`
  END FUNCTION input_Real32

  MODULE PURE FUNCTION input_Real64(default, option) RESULT(ans)
    REAL(REAL64), INTENT(in) :: default
    !! value returned when `option` is absent
    REAL(REAL64), OPTIONAL, INTENT(in) :: option
    !! value returned when it is present
    REAL(REAL64) :: ans
    !! `option` or `default`
  END FUNCTION input_Real64
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                               Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional integer vector or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This version works for integer vectors of kind `INT8`, `INT16`,
! `INT32` and `INT64`. The result has the kind and size of `default`.
!
! @warning
! `option` must have the same size as `default`. A debug build checks this
! and stops the program with `ERROR STOP`. A release build does not check
! it, so a different size gives an undefined result.
! @endwarning
!
! Changes:
!   - 2026-12-12: A debug build checks the size of `option`
!
! Returns:
!   ans : INTEGER, rank 1 - `option` or `default`
!
! Formula:
!   $$\mathrm{ans}_i = \begin{cases}
!     \mathrm{option}_i, & \text{if option is present} \\
!     \mathrm{default}_i, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 3](|base|Utility/examples/Input_test_3.F90)
!
! See also: [[input_Int32]], [[input_Real32vec]], [[input_logicalvec]]

INTERFACE Input
  MODULE PURE FUNCTION input_Int8Vec(default, option) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    INTEGER(INT8), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    INTEGER(INT8) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_Int8Vec

  MODULE PURE FUNCTION input_Int16Vec(default, option) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    INTEGER(INT16), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    INTEGER(INT16) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_Int16Vec

  MODULE PURE FUNCTION input_Int32Vec(default, option) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    INTEGER(INT32), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    INTEGER(INT32) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_Int32Vec

  MODULE PURE FUNCTION input_Int64Vec(default, option) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    INTEGER(INT64), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    INTEGER(INT64) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_Int64Vec
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                               Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional real vector or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This version works for real vectors of kind `REAL32` and `REAL64`.
! The result has the kind and size of `default`.
!
! @warning
! `option` must have the same size as `default`. A debug build checks this
! and stops the program with `ERROR STOP`. A release build does not check
! it, so a different size gives an undefined result.
! @endwarning
!
! Changes:
!   - 2026-12-12: A debug build checks the size of `option`
!
! Returns:
!   ans : REAL, rank 1 - `option` or `default`
!
! Formula:
!   $$\mathrm{ans}_i = \begin{cases}
!     \mathrm{option}_i, & \text{if option is present} \\
!     \mathrm{default}_i, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 4](|base|Utility/examples/Input_test_4.F90)
!
! See also: [[input_Real32]], [[input_Int32Vec]], [[input_logicalvec]]

INTERFACE Input
  MODULE PURE FUNCTION input_Real32vec(default, option) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    REAL(REAL32), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    REAL(REAL32) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_Real32vec

  MODULE PURE FUNCTION input_Real64vec(default, option) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    REAL(REAL64), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    REAL(REAL64) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_Real64vec
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                               Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional integer matrix or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This version works for integer matrices of kind `INT8`, `INT16`,
! `INT32` and `INT64`. A matrix is a rank 2 array. The result has the
! kind and shape of `default`.
!
! @warning
! `option` must have the same shape as `default`. A debug build checks
! this and stops the program with `ERROR STOP`. A release build does not
! check it, so a different shape gives an undefined result.
! @endwarning
!
! Changes:
!   - 2026-12-12: A debug build checks the shape of `option`
!
! Returns:
!   ans : INTEGER, rank 2 - `option` or `default`
!
! Formula:
!   $$\mathrm{ans}_{ij} = \begin{cases}
!     \mathrm{option}_{ij}, & \text{if option is present} \\
!     \mathrm{default}_{ij}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 5](|base|Utility/examples/Input_test_5.F90)
!
! See also: [[input_Int32]], [[input_Real32Array]], [[input_logicalArray]]

INTERFACE Input
  MODULE PURE FUNCTION input_Int8Array(default, option) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    INTEGER(INT8), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    INTEGER(INT8) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_Int8Array

  MODULE PURE FUNCTION input_Int16Array(default, option) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    INTEGER(INT16), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    INTEGER(INT16) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_Int16Array

  MODULE PURE FUNCTION input_Int32Array(default, option) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    INTEGER(INT32), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    INTEGER(INT32) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_Int32Array

  MODULE PURE FUNCTION input_Int64Array(default, option) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    INTEGER(INT64), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    INTEGER(INT64) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_Int64Array
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                                Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional real matrix or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This version works for real matrices of kind `REAL32` and `REAL64`.
! A matrix is a rank 2 array. The result has the kind and shape of
! `default`.
!
! @warning
! `option` must have the same shape as `default`. A debug build checks
! this and stops the program with `ERROR STOP`. A release build does not
! check it, so a different shape gives an undefined result.
! @endwarning
!
! Changes:
!   - 2026-12-12: A debug build checks the shape of `option`
!
! Returns:
!   ans : REAL, rank 2 - `option` or `default`
!
! Formula:
!   $$\mathrm{ans}_{ij} = \begin{cases}
!     \mathrm{option}_{ij}, & \text{if option is present} \\
!     \mathrm{default}_{ij}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 6](|base|Utility/examples/Input_test_6.F90)
!
! See also: [[input_Real32]], [[input_Int32Array]], [[input_logicalArray]]

INTERFACE Input
  MODULE PURE FUNCTION input_Real32Array(default, option) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    REAL(REAL32), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    REAL(REAL32) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_Real32Array

  MODULE PURE FUNCTION input_Real64Array(default, option) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    REAL(REAL64), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    REAL(REAL64) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_Real64Array
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                                Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional string or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! The result has the length of the string it returns.
! It keeps trailing blanks.
! An empty `option` still counts as present, so the result is then an
! empty string.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - `option` or `default`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{option}, & \text{if option is present} \\
!     \mathrm{default}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 7](|base|Utility/examples/Input_test_7.F90)
!
! See also: [[input_Int32]], [[input_Real32]], [[input_logical]]

INTERFACE Input
  MODULE PURE FUNCTION input_String(default, option) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: default
    !! value returned when `option` is absent
    CHARACTER(*), OPTIONAL, INTENT(IN) :: option
    !! value returned when it is present
    CHARACTER(:), ALLOCATABLE :: ans
    !! `option` or `default`
  END FUNCTION input_String
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                                Input@Input
!----------------------------------------------------------------------------

! INTERFACE
!   MODULE PURE FUNCTION input_StringVec(default, option) RESULT(ans)
!     CHARACTER(*), INTENT(IN) :: default(:)
!     CHARACTER(*), OPTIONAL, INTENT(IN) :: option(:)
!     CHARACTER(:), ALLOCATABLE :: ans(:)
!   END FUNCTION input_StringVec
! END INTERFACE

! INTERFACE Input
!   MODULE PROCEDURE input_StringVec
! END INTERFACE Input

!----------------------------------------------------------------------------
!                                                                Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional logical scalar or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! This is useful for optional flags. For example,
! `isok = Input(default=.FALSE., option=flag)`.
!
! Returns:
!   ans : LOGICAL(LGT) - `option` or `default`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{option}, & \text{if option is present} \\
!     \mathrm{default}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 8](|base|Utility/examples/Input_test_8.F90)
!
! See also: [[input_logicalvec]], [[input_Int32]], [[input_Real32]]

INTERFACE Input
  MODULE PURE FUNCTION input_logical(default, option) RESULT(ans)
    LOGICAL(LGT), INTENT(IN) :: default
    !! value returned when `option` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: option
    !! value returned when it is present
    LOGICAL(LGT) :: ans
    !! `option` or `default`
  END FUNCTION input_logical
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                                Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional logical vector or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! The result has the size of `default`.
!
! @warning
! `option` must have the same size as `default`. A debug build checks this
! and stops the program with `ERROR STOP`. A release build does not check
! it, so a different size gives an undefined result.
! @endwarning
!
! Changes:
!   - 2026-12-12: A debug build checks the size of `option`
!
! Returns:
!   ans : LOGICAL(LGT), rank 1 - `option` or `default`
!
! Formula:
!   $$\mathrm{ans}_i = \begin{cases}
!     \mathrm{option}_i, & \text{if option is present} \\
!     \mathrm{default}_i, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 9](|base|Utility/examples/Input_test_9.F90)
!
! See also: [[input_logical]], [[input_Int32Vec]], [[input_Real32vec]]

INTERFACE Input
  MODULE PURE FUNCTION input_logicalvec(default, option) RESULT(ans)
    LOGICAL(LGT), INTENT(IN) :: default(:)
    !! value returned when `option` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: option(:)
    !! value returned when it is present, `SIZE(option) = SIZE(default)`
    LOGICAL(LGT) :: ans(SIZE(default))
    !! `option` or `default`
  END FUNCTION input_logicalvec
END INTERFACE Input

!----------------------------------------------------------------------------
!                                                                Input@Input
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns an optional logical matrix or its default value.
!
! Returns `option` if the caller passes it.
! Otherwise it returns `default`.
!
! A matrix is a rank 2 array. The result has the shape of `default`.
!
! @warning
! `option` must have the same shape as `default`. A debug build checks
! this and stops the program with `ERROR STOP`. A release build does not
! check it, so a different shape gives an undefined result.
! @endwarning
!
! Changes:
!   - 2026-12-12: A debug build checks the shape of `option`
!
! Returns:
!   ans : LOGICAL(LGT), rank 2 - `option` or `default`
!
! Formula:
!   $$\mathrm{ans}_{ij} = \begin{cases}
!     \mathrm{option}_{ij}, & \text{if option is present} \\
!     \mathrm{default}_{ij}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 10](|base|Utility/examples/Input_test_10.F90)
!
! See also: [[input_logical]], [[input_Int32Array]], [[input_Real32Array]]

INTERFACE Input
  MODULE PURE FUNCTION input_logicalArray(default, option) RESULT(ans)
    LOGICAL(LGT), INTENT(IN) :: default(:, :)
    !! value returned when `option` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: option(:, :)
    !! value returned when it is present, same shape as `default`
    LOGICAL(LGT) :: ans(SIZE(default, 1), SIZE(default, 2))
    !! `option` or `default`
  END FUNCTION input_logicalArray
END INTERFACE Input

END MODULE InputUtility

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
! date: 2022-08-05
! summary: Returns arrays with all entries equal to one.
!
! This module provides the generic function `Ones`.
! It returns an array of rank 1 to 4 with every entry equal to one.
! It works like `ones` in Matlab or NumPy.
!
! The last argument `datatype` only selects the type and kind of the
! result. Its value is not used.
!
! ```fortran
! a = Ones(dim1, datatype)
! a = Ones(dim1, dim2, datatype)
! a = Ones(dim1, dim2, dim3, datatype)
! a = Ones(dim1, dim2, dim3, dim4, datatype)
! ```
!
! `Ones` is available for these types:
!
! - integers `INT8`, `INT16`, `INT32` and `INT64`,
! - integers `INT128`, only if you build with `USE_Int128`,
! - reals `REAL32` and `REAL64`.

MODULE OnesUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Int8
USE GlobalData, ONLY: Int16
USE GlobalData, ONLY: Int32
USE GlobalData, ONLY: Int64
USE GlobalData, ONLY: Real32
USE GlobalData, ONLY: Real64
#ifdef USE_Int128
USE GlobalData, ONLY: Int128
#endif
IMPLICIT NONE
PRIVATE

PUBLIC :: Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns an integer vector with all entries equal to one.
!
! Returns an array of shape `(dim1)` filled with ones.
! It is available for `INT8`, `INT16`, `INT32` and `INT64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : INTEGER, rank(1) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i} = 1, \quad i = 1, \dots, \mathrm{dim1}$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Ones_test_1.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_1(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(Int8), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int8) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_1

  MODULE PURE FUNCTION ones_2(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(Int16), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int16) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_2

  MODULE PURE FUNCTION ones_3(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(Int32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int32) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_3

  MODULE PURE FUNCTION ones_4(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(Int64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int64) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_4

#ifdef USE_Int128
  MODULE PURE FUNCTION ones_5(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(Int128), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int128) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_5
#endif
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns a real vector with all entries equal to one.
!
! Returns an array of shape `(dim1)` filled with ones.
! It is available for `REAL32` and `REAL64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : REAL, rank(1) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i} = 1, \quad i = 1, \dots, \mathrm{dim1}$$
!
! Examples
!
! - [test 2](|base|Utility/examples/Ones_test_2.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_6(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    REAL(Real32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real32) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_6

  MODULE PURE FUNCTION ones_7(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    REAL(Real64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real64) :: ans(dim1)
    !! array of shape `(dim1)`, all entries one
  END FUNCTION ones_7
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns an integer matrix with all entries equal to one.
!
! Returns an array of shape `(dim1, dim2)` filled with ones.
! It is available for `INT8`, `INT16`, `INT32` and `INT64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : INTEGER, rank(2) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i,j} = 1 \quad \text{for all indices}$$
!
! Examples
!
! - [test 3](|base|Utility/examples/Ones_test_3.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_8(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(Int8), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int8) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_8

  MODULE PURE FUNCTION ones_9(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(Int16), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int16) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_9

  MODULE PURE FUNCTION ones_10(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(Int32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int32) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_10

  MODULE PURE FUNCTION ones_11(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(Int64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int64) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_11

#ifdef USE_Int128
  MODULE PURE FUNCTION ones_12(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(Int128), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int128) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_12
#endif
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns a real matrix with all entries equal to one.
!
! Returns an array of shape `(dim1, dim2)` filled with ones.
! It is available for `REAL32` and `REAL64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : REAL, rank(2) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i,j} = 1 \quad \text{for all indices}$$
!
! Examples
!
! - [test 4](|base|Utility/examples/Ones_test_4.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_13(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    REAL(Real32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real32) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_13

  MODULE PURE FUNCTION ones_14(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    REAL(Real64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real64) :: ans(dim1, dim2)
    !! array of shape `(dim1, dim2)`, all entries one
  END FUNCTION ones_14
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns an integer rank-3 array with all entries equal to one.
!
! Returns an array of shape `(dim1, dim2, dim3)` filled with ones.
! It is available for `INT8`, `INT16`, `INT32` and `INT64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : INTEGER, rank(3) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i,j,k} = 1 \quad \text{for all indices}$$
!
! Examples
!
! - [test 5](|base|Utility/examples/Ones_test_5.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_15(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(Int8), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int8) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_15

  MODULE PURE FUNCTION ones_16(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(Int16), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int16) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_16

  MODULE PURE FUNCTION ones_17(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(Int32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int32) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_17

  MODULE PURE FUNCTION ones_18(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(Int64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int64) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_18

#ifdef USE_Int128
  MODULE PURE FUNCTION ones_19(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(Int128), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int128) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_19
#endif
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns a real rank-3 array with all entries equal to one.
!
! Returns an array of shape `(dim1, dim2, dim3)` filled with ones.
! It is available for `REAL32` and `REAL64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : REAL, rank(3) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i,j,k} = 1 \quad \text{for all indices}$$
!
! Examples
!
! - [test 6](|base|Utility/examples/Ones_test_6.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_20(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    REAL(Real32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real32) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_20

  MODULE PURE FUNCTION ones_21(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    REAL(Real64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real64) :: ans(dim1, dim2, dim3)
    !! array of shape `(dim1, dim2, dim3)`, all entries one
  END FUNCTION ones_21
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns an integer rank-4 array with all entries equal to one.
!
! Returns an array of shape `(dim1, dim2, dim3, dim4)` filled with ones.
! It is available for `INT8`, `INT16`, `INT32` and `INT64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : INTEGER, rank(4) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i,j,k,l} = 1 \quad \text{for all indices}$$
!
! Examples
!
! - [test 7](|base|Utility/examples/Ones_test_7.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_22(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(Int8), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int8) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_22

  MODULE PURE FUNCTION ones_23(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(Int16), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int16) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_23

  MODULE PURE FUNCTION ones_24(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(Int32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int32) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_24

  MODULE PURE FUNCTION ones_25(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(Int64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int64) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_25

#ifdef USE_Int128
  MODULE PURE FUNCTION ones_26(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(Int128), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    INTEGER(Int128) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_26
#endif
END INTERFACE Ones

!----------------------------------------------------------------------------
!                                                                       Ones
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns a real rank-4 array with all entries equal to one.
!
! Returns an array of shape `(dim1, dim2, dim3, dim4)` filled with ones.
! It is available for `REAL32` and `REAL64`.
!
! The argument `datatype` selects the kind of the result.
! Its value is not used.
! A zero or negative extent gives an empty array.
!
! Returns:
!   ans : REAL, rank(4) - array of ones
!
! Formula:
!   $$\mathrm{ans}_{i,j,k,l} = 1 \quad \text{for all indices}$$
!
! Examples
!
! - [test 8](|base|Utility/examples/Ones_test_8.F90)

INTERFACE Ones
  MODULE PURE FUNCTION ones_27(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    REAL(Real32), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real32) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_27

  MODULE PURE FUNCTION ones_28(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    REAL(Real64), INTENT(IN) :: datatype
    !! selects the kind of `ans`, the value does not matter
    REAL(Real64) :: ans(dim1, dim2, dim3, dim4)
    !! array of shape `(dim1, dim2, dim3, dim4)`, all entries one
  END FUNCTION ones_28
END INTERFACE Ones

END MODULE OnesUtility

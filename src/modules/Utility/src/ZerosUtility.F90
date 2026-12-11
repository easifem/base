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
! date: 2022-10-29
! summary: Returns arrays with all entries equal to zero.
!
! This module has the generic function `Zeros`.
! It returns an array of rank 1 to 4 with every entry equal to zero.
! It works like `zeros` in Matlab or NumPy.
!
! The call forms are:
!
! ```fortran
! a = Zeros(dim1, datatype)
! a = Zeros(dim1, dim2, datatype)
! a = Zeros(dim1, dim2, dim3, datatype)
! a = Zeros(dim1, dim2, dim3, dim4, datatype)
! a = Zeros(s, datatype)
! ```
!
! The last argument `datatype` selects the type and kind of the result.
! Its value is not used.
! In the last form, `s(1)` and `s(2)` give the shape of a matrix.
! For example, `Zeros(SHAPE(b), 0.0_DFP)` returns a zero matrix with the
! shape of `b`.
!
! `Zeros` works for these types:
!
! - integers: `INT8`, `INT16`, `INT32` and `INT64`.
!   `INT128` also works when `USE_Int128` is defined.
!   The last form has no `INT128` version.
! - reals: `REAL32` and `REAL64`.

MODULE ZerosUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
#ifdef USE_Int128
USE GlobalData, ONLY: Int128
#endif
IMPLICIT NONE
PRIVATE

PUBLIC :: Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns an integer vector with all entries equal to zero.
!
! Returns an integer vector of zeros.
! The length of the vector is `dim1`.
! The result is available for `INT8`, `INT16`, `INT32` and `INT64`.
! It is also available for `INT128` when `USE_Int128` is defined.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : vector of length `dim1`, all entries zero
!
! Formula:
!   $$ans_{i} = 0, \quad i = 1, \dots, dim1$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Zeros_test_1.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_1(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(INT8), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT8) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_1

  MODULE PURE FUNCTION Zeros_2(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(INT16), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT16) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_2

  MODULE PURE FUNCTION Zeros_3(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(INT32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT32) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_3

  MODULE PURE FUNCTION Zeros_4(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(INT64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT64) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_4

#ifdef USE_Int128
  MODULE PURE FUNCTION Zeros_5(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(Int128), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(Int128) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_5
#endif
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns a real vector with all entries equal to zero.
!
! Returns a real vector of zeros.
! The length of the vector is `dim1`.
! The result is available for `REAL32` and `REAL64`.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : vector of length `dim1`, all entries zero
!
! Formula:
!   $$ans_{i} = 0, \quad i = 1, \dots, dim1$$
!
! Examples
!
! - [test 2](|base|Utility/examples/Zeros_test_2.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_6(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    REAL(REAL32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL32) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_6

  MODULE PURE FUNCTION Zeros_7(dim1, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    REAL(REAL64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL64) :: ans(dim1)
    !! vector of zeros
  END FUNCTION Zeros_7
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns an integer matrix with all entries equal to zero.
!
! Returns an integer matrix of zeros.
! The shape of the matrix is `(dim1, dim2)`.
! The result is available for `INT8`, `INT16`, `INT32` and `INT64`.
! It is also available for `INT128` when `USE_Int128` is defined.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : matrix of shape `(dim1, dim2)`, all entries zero
!
! Formula:
!   $$ans_{i,j} = 0 \quad \text{for all indices}$$
!
! Examples
!
! - [test 3](|base|Utility/examples/Zeros_test_3.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_8(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(INT8), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT8) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_8

  MODULE PURE FUNCTION Zeros_9(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(INT16), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT16) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_9

  MODULE PURE FUNCTION Zeros_10(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(INT32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT32) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_10

  MODULE PURE FUNCTION Zeros_11(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(INT64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT64) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_11

#ifdef USE_Int128
  MODULE PURE FUNCTION Zeros_12(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(Int128), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(Int128) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_12
#endif
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns a real matrix with all entries equal to zero.
!
! Returns a real matrix of zeros.
! The shape of the matrix is `(dim1, dim2)`.
! The result is available for `REAL32` and `REAL64`.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : matrix of shape `(dim1, dim2)`, all entries zero
!
! Formula:
!   $$ans_{i,j} = 0 \quad \text{for all indices}$$
!
! Examples
!
! - [test 4](|base|Utility/examples/Zeros_test_4.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_13(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    REAL(REAL32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL32) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_13

  MODULE PURE FUNCTION Zeros_14(dim1, dim2, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    REAL(REAL64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL64) :: ans(dim1, dim2)
    !! matrix of zeros
  END FUNCTION Zeros_14
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns an integer rank-3 array with all entries equal to zero.
!
! Returns an integer array of zeros with three dimensions.
! The shape of the array is `(dim1, dim2, dim3)`.
! The result is available for `INT8`, `INT16`, `INT32` and `INT64`.
! It is also available for `INT128` when `USE_Int128` is defined.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : array of shape `(dim1, dim2, dim3)`, all entries zero
!
! Formula:
!   $$ans_{i,j,k} = 0 \quad \text{for all indices}$$
!
! Examples
!
! - [test 5](|base|Utility/examples/Zeros_test_5.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_15(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(INT8), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT8) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_15

  MODULE PURE FUNCTION Zeros_16(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(INT16), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT16) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_16

  MODULE PURE FUNCTION Zeros_17(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(INT32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT32) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_17

  MODULE PURE FUNCTION Zeros_18(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(INT64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT64) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_18

#ifdef USE_Int128
  MODULE PURE FUNCTION Zeros_19(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(Int128), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(Int128) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_19
#endif
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns a real rank-3 array with all entries equal to zero.
!
! Returns a real array of zeros with three dimensions.
! The shape of the array is `(dim1, dim2, dim3)`.
! The result is available for `REAL32` and `REAL64`.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : array of shape `(dim1, dim2, dim3)`, all entries zero
!
! Formula:
!   $$ans_{i,j,k} = 0 \quad \text{for all indices}$$
!
! Examples
!
! - [test 6](|base|Utility/examples/Zeros_test_6.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_20(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    REAL(REAL32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL32) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_20

  MODULE PURE FUNCTION Zeros_21(dim1, dim2, dim3, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    REAL(REAL64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL64) :: ans(dim1, dim2, dim3)
    !! array of zeros
  END FUNCTION Zeros_21
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns an integer rank-4 array with all entries equal to zero.
!
! Returns an integer array of zeros with four dimensions.
! The shape of the array is `(dim1, dim2, dim3, dim4)`.
! The result is available for `INT8`, `INT16`, `INT32` and `INT64`.
! It is also available for `INT128` when `USE_Int128` is defined.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : array of shape `(dim1, dim2, dim3, dim4)`, all entries zero
!
! Formula:
!   $$ans_{i,j,k,l} = 0 \quad \text{for all indices}$$
!
! Examples
!
! - [test 7](|base|Utility/examples/Zeros_test_7.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_22(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(INT8), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT8) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_22

  MODULE PURE FUNCTION Zeros_23(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(INT16), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT16) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_23

  MODULE PURE FUNCTION Zeros_24(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(INT32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT32) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_24

  MODULE PURE FUNCTION Zeros_25(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(INT64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT64) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_25

#ifdef USE_Int128
  MODULE PURE FUNCTION Zeros_26(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    INTEGER(Int128), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(Int128) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_26
#endif
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns a real rank-4 array with all entries equal to zero.
!
! Returns a real array of zeros with four dimensions.
! The shape of the array is `(dim1, dim2, dim3, dim4)`.
! The result is available for `REAL32` and `REAL64`.
!
! `datatype` selects the kind of the result.
! Its value is not used.
! A zero extent gives an empty array.
!
! Returns:
!   ans : array of shape `(dim1, dim2, dim3, dim4)`, all entries zero
!
! Formula:
!   $$ans_{i,j,k,l} = 0 \quad \text{for all indices}$$
!
! Examples
!
! - [test 8](|base|Utility/examples/Zeros_test_8.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_27(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    REAL(REAL32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL32) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_27

  MODULE PURE FUNCTION Zeros_28(dim1, dim2, dim3, dim4, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: dim1
    !! extent of dimension 1
    INTEGER(I4B), INTENT(IN) :: dim2
    !! extent of dimension 2
    INTEGER(I4B), INTENT(IN) :: dim3
    !! extent of dimension 3
    INTEGER(I4B), INTENT(IN) :: dim4
    !! extent of dimension 4
    REAL(REAL64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL64) :: ans(dim1, dim2, dim3, dim4)
    !! array of zeros
  END FUNCTION Zeros_28
END INTERFACE Zeros

!----------------------------------------------------------------------------
!                                                                       Zeros
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-29
! summary: Returns a matrix of zeros whose shape is given by a vector.
!
! Returns a matrix of zeros.
! The shape of the matrix is `(s(1), s(2))`.
!
! This is handy to build a zero matrix with the shape of another matrix,
! for example `Zeros(SHAPE(b), 0.0_DFP)`.
! The result is available for `INT8`, `INT16`, `INT32`, `INT64`,
! `REAL32` and `REAL64`.
!
! `datatype` selects the type and kind of the result.
! Its value is not used.
!
! @note
! `s` must have two entries. The compiler rejects a shorter `s` when it
! knows the size, for example `SHAPE(v)` of a vector `v`.
! A longer `s` is accepted, and the extra entries are ignored.
! @endnote
!
! Returns:
!   ans : matrix of shape `(s(1), s(2))`, all entries zero
!
! Formula:
!   $$ans_{i,j} = 0, \quad i \le s_1, \ j \le s_2$$
!
! Examples
!
! - [test 9](|base|Utility/examples/Zeros_test_9.F90)

INTERFACE Zeros
  MODULE PURE FUNCTION Zeros_29_Int8(s, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! shape of the result
    INTEGER(INT8), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT8) :: ans(s(1), s(2))
    !! matrix of zeros
  END FUNCTION Zeros_29_Int8

  MODULE PURE FUNCTION Zeros_29_Int16(s, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! shape of the result
    INTEGER(INT16), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT16) :: ans(s(1), s(2))
    !! matrix of zeros
  END FUNCTION Zeros_29_Int16

  MODULE PURE FUNCTION Zeros_29_Int32(s, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! shape of the result
    INTEGER(INT32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT32) :: ans(s(1), s(2))
    !! matrix of zeros
  END FUNCTION Zeros_29_Int32

  MODULE PURE FUNCTION Zeros_29_Int64(s, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! shape of the result
    INTEGER(INT64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    INTEGER(INT64) :: ans(s(1), s(2))
    !! matrix of zeros
  END FUNCTION Zeros_29_Int64

  MODULE PURE FUNCTION Zeros_29_Real32(s, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! shape of the result
    REAL(REAL32), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL32) :: ans(s(1), s(2))
    !! matrix of zeros
  END FUNCTION Zeros_29_Real32

  MODULE PURE FUNCTION Zeros_29_Real64(s, datatype) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! shape of the result
    REAL(REAL64), INTENT(IN) :: datatype
    !! any value of the wanted kind
    REAL(REAL64) :: ans(s(1), s(2))
    !! matrix of zeros
  END FUNCTION Zeros_29_Real64
END INTERFACE Zeros

END MODULE ZerosUtility

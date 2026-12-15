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
! date: 2021-03-22
! summary: Returns the first or the second half of an array or a string.
!
! This module provides the generic function `SPLIT`.
! It returns the first or the second half of a vector or a string.
! `SPLIT(x, 1)` is the first half and `SPLIT(x, 2)` is the second half.
!
! For an odd size, the middle entry goes to the second half.
! `SPLIT(x, 1)` has `SIZE(x)/2` entries and `SPLIT(x, 2)` has the rest.
!
! `SPLIT` works for these types.
!
! - Integer vectors of kind `INT8`, `INT16`, `INT32` and `INT64`.
! - Real vectors of kind `REAL32` and `REAL64`.
! - Strings of type `CHARACTER(*)`.

MODULE SplitUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE
PUBLIC :: SPLIT

!----------------------------------------------------------------------------
!                                                                     SPLIT
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the first or the second half of an integer vector.
!
! Returns the first or the second half of an integer vector.
! It works for `INT8`, `INT16`, `INT32` and `INT64` vectors.
! Let `n` be `SIZE(x)`.
!
! - If `section` is 1, it returns `x(1:n/2)`.
! - If `section` is 2, it returns `x(n/2+1:n)`.
! - For any other `section`, it returns an empty vector.
!
! The division `n/2` is an integer division.
! For an odd `n`, the middle entry goes to the second half.
! If `n` is 1, the first half is empty and the second half is `[x(1)]`.
!
! Returns:
!   ans : INTEGER, ALLOCATABLE, rank(1) - the selected half, same kind as `x`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     x_{1:\lfloor n/2 \rfloor}, & \text{section} = 1 \\
!     x_{\lfloor n/2 \rfloor + 1:n}, & \text{section} = 2
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|SplitUtility/examples/Split_test_1.F90)
! - [test 4](|base|SplitUtility/examples/Split_test_4.F90)
!   with a `section` other than 1 and 2

INTERFACE SPLIT
  MODULE PURE FUNCTION split_Int8(x, section) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: x(:)
    !! Input vector, `n = SIZE(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty vector.
    INTEGER(INT8), ALLOCATABLE :: ans(:)
    !! Selected half of `x`
  END FUNCTION split_Int8

  MODULE PURE FUNCTION split_Int16(x, section) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: x(:)
    !! Input vector, `n = SIZE(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty vector.
    INTEGER(INT16), ALLOCATABLE :: ans(:)
    !! Selected half of `x`
  END FUNCTION split_Int16

  MODULE PURE FUNCTION split_Int32(x, section) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: x(:)
    !! Input vector, `n = SIZE(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty vector.
    INTEGER(INT32), ALLOCATABLE :: ans(:)
    !! Selected half of `x`
  END FUNCTION split_Int32

  MODULE PURE FUNCTION split_Int64(x, section) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: x(:)
    !! Input vector, `n = SIZE(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty vector.
    INTEGER(INT64), ALLOCATABLE :: ans(:)
    !! Selected half of `x`
  END FUNCTION split_Int64
END INTERFACE SPLIT

!----------------------------------------------------------------------------
!                                                                      SPLIT
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the first or the second half of a real vector.
!
! Returns the first or the second half of a real vector.
! It works for `REAL32` and `REAL64` vectors.
! Let `n` be `SIZE(x)`.
!
! - If `section` is 1, it returns `x(1:n/2)`.
! - If `section` is 2, it returns `x(n/2+1:n)`.
! - For any other `section`, it returns an empty vector.
!
! The division `n/2` is an integer division.
! For an odd `n`, the middle entry goes to the second half.
! If `n` is 1, the first half is empty and the second half is `[x(1)]`.
!
! Returns:
!   ans : REAL, ALLOCATABLE, rank(1) - the selected half, same kind as `x`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     x_{1:\lfloor n/2 \rfloor}, & \text{section} = 1 \\
!     x_{\lfloor n/2 \rfloor + 1:n}, & \text{section} = 2
!   \end{cases}$$
!
! Examples
!
! - [test 2](|base|SplitUtility/examples/Split_test_2.F90)
! - [test 4](|base|SplitUtility/examples/Split_test_4.F90)
!   with a `section` other than 1 and 2

INTERFACE SPLIT
  MODULE PURE FUNCTION split_Real32(x, section) RESULT(ans)
    REAL(REAL32), DIMENSION(:), INTENT(IN) :: x
    !! Input vector, `n = SIZE(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty vector.
    REAL(REAL32), DIMENSION(:), ALLOCATABLE :: ans
    !! Selected half of `x`
  END FUNCTION split_Real32

  MODULE PURE FUNCTION split_Real64(x, section) RESULT(ans)
    REAL(REAL64), DIMENSION(:), INTENT(IN) :: x
    !! Input vector, `n = SIZE(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty vector.
    REAL(REAL64), DIMENSION(:), ALLOCATABLE :: ans
    !! Selected half of `x`
  END FUNCTION split_Real64
END INTERFACE SPLIT

!----------------------------------------------------------------------------
!                                                                    SPLIT
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the first or the second half of a string.
!
! Returns the first or the second half of a string.
! Let `n` be `LEN(x)`.
!
! - If `section` is 1, it returns `x(1:n/2)`.
! - If `section` is 2, it returns `x(n/2+1:n)`.
! - For any other `section`, it returns an empty string.
!
! The division `n/2` is an integer division.
! For an odd `n`, the middle character goes to the second half.
! If `n` is 1, the first half is empty and the second half is `x`.
!
! @note
! Trailing blanks of `x` count in `n` and stay in the result.
! @endnote
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the selected half of `x`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     x_{1:\lfloor n/2 \rfloor}, & \text{section} = 1 \\
!     x_{\lfloor n/2 \rfloor + 1:n}, & \text{section} = 2 \\
!     \text{""}, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 3](|base|SplitUtility/examples/Split_test_3.F90)

INTERFACE SPLIT
  MODULE PURE FUNCTION split_char(x, section) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: x
    !! Input string, `n = LEN(x)`
    INTEGER(I4B), INTENT(IN) :: section
    !! 1 returns the first half, 2 returns the second half.
    !! Any other value returns an empty string.
    CHARACTER(:), ALLOCATABLE :: ans
    !! Selected half of `x`
  END FUNCTION split_char
END INTERFACE SPLIT

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SplitUtility

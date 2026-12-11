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
! date: 2022-01-01
! summary: Binomial coefficients through the generic function `Binom`
!
! This module provides the generic function `Binom`.
! It computes the binomial coefficient, the number of ways to choose
! `k` items from `n` items.
!
! $$
! C_{k}^{n}
! $$
!
! The function accepts `INT8`, `INT16`, `INT32` and `INT64` integers.
! It returns a `REAL32` or `REAL64` number.

MODULE BinomUtility
USE GlobalData, ONLY: DFP, LGT, I4B
USE GlobalData, ONLY: INT8, INT16, INT32, INT64
USE GlobalData, ONLY: REAL32, REAL64
IMPLICIT NONE
PRIVATE
PUBLIC :: Binom

!----------------------------------------------------------------------------
!                                                                Binom
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-01
! summary: Computes the binomial coefficient $C_{k}^{n}$ as a real number
!
! Returns the binomial coefficient $C_{k}^{n}$ of `n` and `k`.
! The result is a real number, not an integer.
! It is exact as long as `REAL32` or `REAL64` can hold `k` times the result
! without rounding.
! Larger results can differ from the exact integer by a rounding error.
!
! The argument `kind` selects the real kind of the result.
! Only its kind matters, its value is not used.
! Pass `1.0_REAL32` for a `REAL32` result.
! Pass `1.0_REAL64` for a `REAL64` result.
!
! The integer kind of `n` and `k` must be the same.
! Each pair of integer kind and real kind has its own procedure.
!
! @note
! If `k` is negative, the result is 0.
! If `k` is greater than `n`, and `n` is not negative, the result is 0.
! @endnote
!
! Changes:
!   - 2026-12-11: Small results are exact integers.
!   - 2026-12-11: The result is 0 for negative `k`.
!   - 2026-12-12: No `Infinity` or `NaN` for large `k` when the result is
!     small.
!
! Returns:
!   ans : REAL32 or REAL64 - the binomial coefficient
!
! Formula:
!   $$ C_{k}^{n} = \prod_{i=1}^{k} \frac{n-i+1}{i} $$
!
! Examples
!
! - [test 1](|base|Utility/examples/Binom_test_1.F90)
!   shows $C_{m}^{4}$ for $m=0,1,2,3,4$
! - [test 2](|base|Utility/examples/Binom_test_2.F90)
!   checks known values and identities
! - [test 3](|base|Utility/examples/Binom_test_3.F90)
!   checks that the result is an exact integer
! - [test 4](|base|Utility/examples/Binom_test_4.F90)
!   shows negative `k`
! - [test 5](|base|Utility/examples/Binom_test_5.F90)
!   shows large `n` and `k`

INTERFACE Binom
  MODULE PURE FUNCTION Real32_Binom_Int8(n, k, kind) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT8), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL32), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL32) :: ans
    !! binomial coefficient
  END FUNCTION Real32_Binom_Int8

  MODULE PURE FUNCTION Real32_Binom_Int16(n, k, kind) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT16), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL32), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL32) :: ans
    !! binomial coefficient
  END FUNCTION Real32_Binom_Int16

  MODULE PURE FUNCTION Real32_Binom_Int32(n, k, kind) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT32), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL32), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL32) :: ans
    !! binomial coefficient
  END FUNCTION Real32_Binom_Int32

  MODULE PURE FUNCTION Real32_Binom_Int64(n, k, kind) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT64), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL32), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL32) :: ans
    !! binomial coefficient
  END FUNCTION Real32_Binom_Int64

  MODULE PURE FUNCTION Real64_Binom_Int8(n, k, kind) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT8), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL64), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL64) :: ans
    !! binomial coefficient
  END FUNCTION Real64_Binom_Int8

  MODULE PURE FUNCTION Real64_Binom_Int16(n, k, kind) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT16), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL64), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL64) :: ans
    !! binomial coefficient
  END FUNCTION Real64_Binom_Int16

  MODULE PURE FUNCTION Real64_Binom_Int32(n, k, kind) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT32), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL64), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL64) :: ans
    !! binomial coefficient
  END FUNCTION Real64_Binom_Int32

  MODULE PURE FUNCTION Real64_Binom_Int64(n, k, kind) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: n
    !! total number of items
    INTEGER(INT64), INTENT(IN) :: k
    !! number of chosen items
    REAL(REAL64), INTENT(IN) :: kind
    !! selects the real kind of the result, its value is not used
    REAL(REAL64) :: ans
    !! binomial coefficient
  END FUNCTION Real64_Binom_Int64
END INTERFACE Binom

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BinomUtility

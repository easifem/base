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

MODULE ApproxUtility
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: REAL32, REAL64
USE GlobalData, ONLY: INT8, INT16, INT32, INT64
IMPLICIT NONE
PRIVATE
PUBLIC :: OPERATOR(.APPROXEQ.)
PUBLIC :: OPERATOR(.APPROXEQA.)
PUBLIC :: OPERATOR(.APPROXEQR.)
PUBLIC :: OPERATOR(.APPROXEQF.)
PUBLIC :: OPERATOR(.APPROXLE.)
PUBLIC :: OPERATOR(.APPROXGE.)
PUBLIC :: SOFTEQ
PUBLIC :: SOFTEQR
PUBLIC :: SOFTLE
PUBLIC :: SOFTLT
PUBLIC :: SOFTGE
PUBLIC :: SOFTGT
PUBLIC :: OPERATOR(==)
PUBLIC :: OPERATOR(/=)
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: isNumeric
PUBLIC :: CharToNumber

!----------------------------------------------------------------------------
!                                                     APPROXEQ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `a` and `b` are equal within an absolute tolerance
!
! This operator compares `a` and `b` with a fixed absolute tolerance.
! The tolerance is `1.0E-10` for `REAL64` and `1.0E-6` for `REAL32`.
! It is the cheapest comparison, so use it whenever it is accurate enough.
! It is not suited to very large or very small numbers.
! For those, use [[OPERATOR(.APPROXEQR.)]].
!
! The arguments are all `REAL32` or all `REAL64`.
! The operator is elemental.
! The operator `.APPROXEQA.` is an alias of `.APPROXEQ.`.
!
! Changes:
!   - 2026-12-11: The tolerance is not zero anymore.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `a` and `b` are equal within the tolerance
!
! Formula:
!   $$ \vert a - b \vert \le \epsilon $$
!   where \( \epsilon \) is the tolerance.
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/ApproxEq_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/ApproxEq_test_2.F90)
!
! See also: [[OPERATOR(.APPROXEQR.)]], [[OPERATOR(.APPROXEQF.)]]

INTERFACE OPERATOR(.APPROXEQ.)
  MODULE PURE ELEMENTAL FUNCTION approxeq_1(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a
    !! first number
    REAL(REAL32), INTENT(IN) :: b
    !! second number
    LOGICAL(LGT) :: ans
    !! result of the comparison
  END FUNCTION approxeq_1

  MODULE PURE ELEMENTAL FUNCTION approxeq_2(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a
    !! first number
    REAL(REAL64), INTENT(IN) :: b
    !! second number
    LOGICAL(LGT) :: ans
    !! result of the comparison
  END FUNCTION approxeq_2
END INTERFACE OPERATOR(.APPROXEQ.)

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Alias of `.APPROXEQ.`
!
! This operator does the same as [[OPERATOR(.APPROXEQ.)]].
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `a` and `b` are equal within the tolerance
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/ApproxEq_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/ApproxEq_test_2.F90)
!
! See also: [[OPERATOR(.APPROXEQ.)]]

INTERFACE OPERATOR(.APPROXEQA.)
  MODULE PROCEDURE approxeq_1, approxeq_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     APPROXR@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `a` and `b` are equal within a relative tolerance
!
! This operator compares `a` and `b` with a tolerance that scales with
! their size.
! Use it when `a` and `b` have the same magnitude, and that magnitude is
! very large or very small.
!
! The tolerance is `eps` plus `eps` times the larger of `ABS(a)` and
! `ABS(b)`.
! Here `eps` is 1.5 times `EPSILON` of the kind.
! It is about `3.3E-16` for `REAL64` and `1.8E-7` for `REAL32`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The operator is elemental.
!
! Changes:
!   - 2026-12-11: The tolerance is not zero anymore.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `a` and `b` are equal within the tolerance
!
! Formula:
!   $$ \vert a - b \vert \le \epsilon + \epsilon \max(\vert a \vert,
!      \vert b \vert) $$
!   where \( \epsilon \) is `eps`.
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/ApproxEq_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/ApproxEq_test_2.F90)
!
! See also: [[OPERATOR(.APPROXEQ.)]], [[SOFTEQR]]

INTERFACE OPERATOR(.APPROXEQR.)
  MODULE PURE ELEMENTAL FUNCTION approxeqr_1(a, b) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: a
    !! first number
    REAL(REAL32), INTENT(IN) :: b
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxeqr_1

  MODULE PURE ELEMENTAL FUNCTION approxeqr_2(a, b) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: a
    !! first number
    REAL(REAL64), INTENT(IN) :: b
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxeqr_2
END INTERFACE OPERATOR(.APPROXEQR.)

!----------------------------------------------------------------------------
!                                                    APPROXEQF@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `a` and `b` are within 10 units in the last place
!
! This operator compares the binary representation of `a` and `b`.
! The numbers are equal if they are at most 10 representable
! floating point numbers apart.
! The unit of this distance is the unit in the last place (ULP).
!
! If `a` and `b` have opposite signs, the operator falls back to
! [[OPERATOR(.APPROXEQ.)]].
!
! A `NaN` is not equal to any number, not even to itself. `Infinity` is
! equal only to `Infinity` of the same sign.
!
! The arguments are all `REAL32` or all `REAL64`.
! The operator is elemental.
!
! @note
! The comparison breaks down near zero.
! @endnote
!
! Changes:
!   - 2026-12-11: Compares all bits of `REAL64` numbers, not only 32.
!   - 2026-12-12: `NaN` is not equal to itself, nor `Infinity` to `HUGE`.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `a` and `b` are at most 10 ULP apart
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/ApproxEqF_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/ApproxEqF_test_2.F90)
! - [test 3](|base|ApproxUtility/examples/ApproxEqF_test_3.F90)
!   with `NaN` and `Infinity`
!
! See also: [[OPERATOR(.APPROXEQ.)]], [[OPERATOR(.APPROXEQR.)]]

INTERFACE OPERATOR(.APPROXEQF.)
  MODULE PURE ELEMENTAL FUNCTION approxeqf_1(a, b) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: a
    !! first number
    REAL(REAL32), INTENT(IN) :: b
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxeqf_1

  MODULE PURE ELEMENTAL FUNCTION approxeqf_2(a, b) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: a
    !! first number
    REAL(REAL64), INTENT(IN) :: b
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxeqf_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    APPROXLE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` is approximately less than or equal to `r2`
!
! This operator allows `r1` to exceed `r2` by a small tolerance.
! The tolerance is `1.0E-10` for `REAL64` and `1.0E-6` for `REAL32`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The operator is elemental.
!
! Changes:
!   - 2026-12-11: The tolerance is not zero anymore.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `r1 - r2` is at most the tolerance
!
! Formula:
!   $$ r_1 \le r_2 + \epsilon $$
!   where \( \epsilon \) is the tolerance.
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/ApproxLE_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/ApproxLE_test_2.F90)
!
! See also: [[OPERATOR(.APPROXGE.)]], [[SOFTLE]]

INTERFACE OPERATOR(.APPROXLE.)
  MODULE PURE ELEMENTAL FUNCTION approxle_1(r1, r2) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxle_1

  MODULE PURE ELEMENTAL FUNCTION approxle_2(r1, r2) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxle_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    APPROXGE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` is approximately greater than or equal to `r2`
!
! This operator allows `r1` to fall below `r2` by a small tolerance.
! The tolerance is `1.0E-10` for `REAL64` and `1.0E-6` for `REAL32`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The operator is elemental.
!
! Changes:
!   - 2026-12-11: The tolerance is not zero anymore.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `r2 - r1` is at most the tolerance
!
! Formula:
!   $$ r_1 \ge r_2 - \epsilon $$
!   where \( \epsilon \) is the tolerance.
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/ApproxLE_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/ApproxLE_test_2.F90)
!
! See also: [[OPERATOR(.APPROXLE.)]], [[SOFTGE]]

INTERFACE OPERATOR(.APPROXGE.)
  MODULE PURE ELEMENTAL FUNCTION approxge_1(r1, r2) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxge_1

  MODULE PURE ELEMENTAL FUNCTION approxge_2(r1, r2) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION approxge_2
END INTERFACE OPERATOR(.APPROXGE.)

!----------------------------------------------------------------------------
!                                                      SOFTEQ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` and `r2` are equal within `tol`
!
! This function compares `r1` and `r2` with the absolute tolerance `tol`.
! The result is `.TRUE.` when the difference is at most `tol`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The function is elemental.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `ABS(r1 - r2) <= tol`
!
! Formula:
!   $$ \vert r_1 - r_2 \vert \le tol $$
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/SoftEq_test_1.F90)
!
! See also: [[SOFTEQR]]

INTERFACE SOFTEQ
  MODULE PURE ELEMENTAL FUNCTION softeq_1(r1, r2, tol) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    REAL(REAL32), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softeq_1

  MODULE PURE ELEMENTAL FUNCTION softeq_2(r1, r2, tol) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    REAL(REAL64), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softeq_2
END INTERFACE SOFTEQ

!----------------------------------------------------------------------------
!                                                     SOFTEQR@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` and `r2` are equal within a relative `tol`
!
! This function compares `r1` and `r2` with a tolerance that scales with
! their size.
! The tolerance is `tol` times the larger of `ABS(r1)` and `ABS(r2)`.
! The function also adds `eps`, which is 1.5 times `EPSILON` of the kind.
! It makes the comparison work for numbers close to zero.
!
! The arguments are all `REAL32` or all `REAL64`.
! The function is elemental.
!
! Changes:
!   - 2026-12-11: The absolute term `eps` is not zero anymore.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if the numbers are equal within the tolerance
!
! Formula:
!   $$ \vert r_1 - r_2 \vert \le \epsilon + tol \max(\vert r_1 \vert,
!      \vert r_2 \vert) $$
!   where \( \epsilon \) is `eps`.
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/SoftEq_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/SoftEq_test_2.F90)
!
! See also: [[SOFTEQ]]

INTERFACE SOFTEQR
  MODULE PURE ELEMENTAL FUNCTION softeqr_1(r1, r2, tol) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    REAL(REAL32), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softeqr_1

  MODULE PURE ELEMENTAL FUNCTION softeqr_2(r1, r2, tol) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    REAL(REAL64), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softeqr_2
END INTERFACE SOFTEQR

!----------------------------------------------------------------------------
!                                                       SOFTLE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` is softly less than or equal to `r2`
!
! This function allows `r1` to exceed `r2` by at most `tol`.
! The result is `.TRUE.` when `r1 <= r2 + tol`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The function is elemental.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `r1 <= r2 + tol`
!
! Formula:
!   $$ r_1 \le r_2 + tol $$
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/SoftLE_test_1.F90)
!
! See also: [[SOFTLT]], [[SOFTGE]]

INTERFACE SOFTLE
  MODULE PURE ELEMENTAL FUNCTION softle_1(r1, r2, tol) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    REAL(REAL32), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softle_1

  MODULE PURE ELEMENTAL FUNCTION softle_2(r1, r2, tol) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    REAL(REAL64), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softle_2
END INTERFACE SOFTLE

!----------------------------------------------------------------------------
!                                                      SOFTLT@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` is softly less than `r2`
!
! This function checks that `r1` is smaller than `r2` by more than `tol`.
! The result is `.TRUE.` when `r1 < r2 - tol`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The function is elemental.
!
! @note
! If `r1` and `r2` differ by `tol` or less, the result is `.FALSE.`.
! @endnote
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `r1 < r2 - tol`
!
! Formula:
!   $$ r_1 < r_2 - tol $$
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/SoftLE_test_1.F90)
!
! See also: [[SOFTLE]], [[SOFTGT]]

INTERFACE SOFTLT
  MODULE PURE ELEMENTAL FUNCTION softlt_1(r1, r2, tol) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    REAL(REAL32), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softlt_1

  MODULE PURE ELEMENTAL FUNCTION softlt_2(r1, r2, tol) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    REAL(REAL64), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! result of the comparison
  END FUNCTION softlt_2
END INTERFACE SOFTLT

!----------------------------------------------------------------------------
!                                                       SOFTGE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` is softly greater than or equal to `r2`
!
! This function allows `r1` to fall below `r2` by at most `tol`.
! The result is `.TRUE.` when `r1 + tol >= r2`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The function is elemental.
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `r1 + tol >= r2`
!
! Formula:
!   $$ r_1 + tol \ge r_2 $$
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/SoftLE_test_1.F90)
!
! See also: [[SOFTGT]], [[SOFTLE]]

INTERFACE SOFTGE
  MODULE PURE ELEMENTAL FUNCTION softge_1(r1, r2, tol) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    REAL(REAL32), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `r1 + tol >= r2`
  END FUNCTION softge_1

  MODULE PURE ELEMENTAL FUNCTION softge_2(r1, r2, tol) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    REAL(REAL64), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `r1 + tol >= r2`
  END FUNCTION softge_2
END INTERFACE SOFTGE

!----------------------------------------------------------------------------
!                                                      SOFTGT@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if `r1` is softly greater than `r2`
!
! This function checks that `r1` exceeds `r2` by more than `tol`.
! The result is `.TRUE.` when `r1 > r2 + tol`.
!
! The arguments are all `REAL32` or all `REAL64`.
! The function is elemental.
!
! @note
! If `r1` and `r2` differ by `tol` or less, the result is `.FALSE.`.
! @endnote
!
! Returns:
!   ans : LOGICAL - `.TRUE.` if `r1 > r2 + tol`
!
! Formula:
!   $$ r_1 > r_2 + tol $$
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/SoftLE_test_1.F90)
!
! See also: [[SOFTGE]], [[SOFTLT]]

INTERFACE SOFTGT
  MODULE PURE ELEMENTAL FUNCTION softgt_1(r1, r2, tol) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: r1
    !! first number
    REAL(REAL32), INTENT(IN) :: r2
    !! second number
    REAL(REAL32), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `r1 > r2 + tol`
  END FUNCTION softgt_1

  MODULE PURE ELEMENTAL FUNCTION softgt_2(r1, r2, tol) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: r1
    !! first number
    REAL(REAL64), INTENT(IN) :: r2
    !! second number
    REAL(REAL64), INTENT(IN) :: tol
    !! tolerance
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `r1 > r2 + tol`
  END FUNCTION softgt_2
END INTERFACE SOFTGT

!----------------------------------------------------------------------------
!                                                           EQ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if two logical values are equal
!
! This operator compares two logical values.
! The result is `.TRUE.` when both are `.TRUE.` or both are `.FALSE.`.
! The operator is elemental.
!
! Returns:
!   ans : LOGICAL - `l1 .EQV. l2`
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/EqualTo_test_1.F90)
!
! See also: [[OPERATOR(/=)]]

INTERFACE OPERATOR(==)
  MODULE PURE ELEMENTAL FUNCTION equalto_1(l1, l2) RESULT(Ans)
    LOGICAL(LGT), INTENT(IN) :: l1
    !! first logical value
    LOGICAL(LGT), INTENT(IN) :: l2
    !! second logical value
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `l1` and `l2` are equal
  END FUNCTION equalto_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           EQ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if two logical values differ
!
! This operator compares two logical values.
! The result is `.TRUE.` when exactly one of them is `.TRUE.`.
! The operator is elemental.
!
! Returns:
!   ans : LOGICAL - `l1 .NEQV. l2`
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/EqualTo_test_1.F90)
!
! See also: [[OPERATOR(==)]]

INTERFACE OPERATOR(/=)
  MODULE PURE ELEMENTAL FUNCTION notequalto_1(l1, l2) RESULT(Ans)
    LOGICAL(LGT), INTENT(IN) :: l1
    !! first logical value
    LOGICAL(LGT), INTENT(IN) :: l2
    !! second logical value
    LOGICAL(LGT) :: Ans
    !! `.TRUE.` if `l1` and `l2` differ
  END FUNCTION notequalto_1
END INTERFACE OPERATOR(/=)

!----------------------------------------------------------------------------
!                                                 CharToNumber@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Assigns a string to an integer, a real or a logical value
!
! This assignment reads the number written in the string `c`.
! For a number, `c` may have leading or trailing blanks.
! Supported targets are `INT8`, `INT16`, `INT32`, `INT64`, `REAL32`,
! `REAL64` and `LOGICAL`.
! All procedures are elemental.
!
! - For an integer, `c` holds an integer such as `"128"` or `"-7"`.
! - For a real, `c` holds a real such as `"1.25"` or `"2.5E+02"`.
!   Digits without a decimal point give a whole number.
! - For a logical, the result is `.TRUE.` if `c` is `"true"`, `".true."`,
!   `"t"` or `".t."`, in upper or lower case. `c` may have leading or
!   trailing blanks. Any other string gives `.FALSE.`.
!
! @warning
! The integer and real procedures do not check `c`. A string that is
! not a valid number stops the program with a run-time read error.
! If `c` can be wrong, call [[CharToNumber]] with the argument `stat`.
! @endwarning
!
! @note
! A blank string gives 0, and blanks inside the number have no effect.
! For example, `"1 2"` gives 12.
! @endnote
!
! Changes:
!   - 2026-12-12: The logical procedure ignores case and blanks at both
!     ends. It also accepts `".true."`, `"t"` and `".t."`.
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/CharToNumber_test_1.F90)
! - [test 3](|base|ApproxUtility/examples/CharToNumber_test_3.F90)
!   with a logical value
!
! See also: [[CharToNumber]], [[isNumeric]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE ELEMENTAL SUBROUTINE AssignChar1(i, c)
    INTEGER(INT8), INTENT(OUT) :: i
    !! integer that receives the value
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
  END SUBROUTINE AssignChar1

  MODULE PURE ELEMENTAL SUBROUTINE AssignChar2(i, c)
    INTEGER(INT16), INTENT(OUT) :: i
    !! integer that receives the value
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
  END SUBROUTINE AssignChar2

  MODULE PURE ELEMENTAL SUBROUTINE AssignChar3(i, c)
    INTEGER(INT32), INTENT(OUT) :: i
    !! integer that receives the value
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
  END SUBROUTINE AssignChar3

  MODULE PURE ELEMENTAL SUBROUTINE AssignChar4(i, c)
    INTEGER(INT64), INTENT(OUT) :: i
    !! integer that receives the value
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
  END SUBROUTINE AssignChar4

  MODULE PURE ELEMENTAL SUBROUTINE AssignChar5(s, c)
    REAL(REAL32), INTENT(OUT) :: s
    !! real that receives the value
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
  END SUBROUTINE AssignChar5

  MODULE PURE ELEMENTAL SUBROUTINE AssignChar6(s, c)
    REAL(REAL64), INTENT(OUT) :: s
    !! real that receives the value
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
  END SUBROUTINE AssignChar6

  MODULE PURE ELEMENTAL SUBROUTINE AssignChar7(b, c)
    LOGICAL(LGT), INTENT(OUT) :: b
    !! `.TRUE.` if `c` is a form of `"true"`, otherwise `.FALSE.`
    CHARACTER(*), INTENT(IN) :: c
    !! string to convert
  END SUBROUTINE AssignChar7
END INTERFACE

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Converts a string to a number or a logical value
!
! This subroutine reads the number in `c` and stores it in the first
! argument.
! It has the same specific procedures as `ASSIGNMENT(=)`, so it follows
! the same rules.
! Use it when a call reads better than an assignment.
!
! @warning
! Without the argument `stat`, a string that is not a valid number can
! stop the program. Pass `stat` to detect wrong input.
! @endwarning
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/CharToNumber_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/CharToNumber_test_2.F90)
!   with `stat`
!
! See also: [[ASSIGNMENT(=)]]

INTERFACE CharToNumber
  MODULE PROCEDURE AssignChar1, AssignChar2, AssignChar3, AssignChar4, &
    AssignChar5, AssignChar6, AssignChar7
END INTERFACE CharToNumber

!----------------------------------------------------------------------------
!                                                 CharToNumber@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Converts a string to a number and reports wrong input
!
! This subroutine reads the number in `c` and never stops the program.
! It sets `stat` to 0 if `c` holds a valid number.
! Otherwise it sets `stat` to a nonzero value and the number to 0.
!
! The string `c` may have leading or trailing blanks.
! The following strings are wrong input.
!
! - An empty or blank string.
! - A string that is not a number, such as `"abc"`.
! - A string with a blank or a comma inside, such as `"1 2"`.
! - A number out of range, such as `"300"` for `INT8`.
!
! The target is `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` or `REAL64`.
! The procedures are elemental.
!
! Examples
!
! - [test 2](|base|ApproxUtility/examples/CharToNumber_test_2.F90)
!
! See also: [[ASSIGNMENT(=)]], [[isNumeric]]

INTERFACE CharToNumber
  MODULE PURE ELEMENTAL SUBROUTINE CharToNumber1(i, c, stat)
    INTEGER(INT8), INTENT(OUT) :: i
    !! integer that receives the value, 0 if `c` is wrong
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
    INTEGER(I4B), INTENT(OUT) :: stat
    !! 0 if `c` is a valid number, otherwise nonzero
  END SUBROUTINE CharToNumber1

  MODULE PURE ELEMENTAL SUBROUTINE CharToNumber2(i, c, stat)
    INTEGER(INT16), INTENT(OUT) :: i
    !! integer that receives the value, 0 if `c` is wrong
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
    INTEGER(I4B), INTENT(OUT) :: stat
    !! 0 if `c` is a valid number, otherwise nonzero
  END SUBROUTINE CharToNumber2

  MODULE PURE ELEMENTAL SUBROUTINE CharToNumber3(i, c, stat)
    INTEGER(INT32), INTENT(OUT) :: i
    !! integer that receives the value, 0 if `c` is wrong
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
    INTEGER(I4B), INTENT(OUT) :: stat
    !! 0 if `c` is a valid number, otherwise nonzero
  END SUBROUTINE CharToNumber3

  MODULE PURE ELEMENTAL SUBROUTINE CharToNumber4(i, c, stat)
    INTEGER(INT64), INTENT(OUT) :: i
    !! integer that receives the value, 0 if `c` is wrong
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
    INTEGER(I4B), INTENT(OUT) :: stat
    !! 0 if `c` is a valid number, otherwise nonzero
  END SUBROUTINE CharToNumber4

  MODULE PURE ELEMENTAL SUBROUTINE CharToNumber5(s, c, stat)
    REAL(REAL32), INTENT(OUT) :: s
    !! real that receives the value, 0 if `c` is wrong
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
    INTEGER(I4B), INTENT(OUT) :: stat
    !! 0 if `c` is a valid number, otherwise nonzero
  END SUBROUTINE CharToNumber5

  MODULE PURE ELEMENTAL SUBROUTINE CharToNumber6(s, c, stat)
    REAL(REAL64), INTENT(OUT) :: s
    !! real that receives the value, 0 if `c` is wrong
    CHARACTER(*), INTENT(IN) :: c
    !! string that holds the number
    INTEGER(I4B), INTENT(OUT) :: stat
    !! 0 if `c` is a valid number, otherwise nonzero
  END SUBROUTINE CharToNumber6
END INTERFACE CharToNumber

!----------------------------------------------------------------------------
!                                                    IsNumeric@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns true if a string holds an integer or a real number
!
! This function checks that `char_str` is a number such as `"12"`, `"-3"`,
! `"1.2"` or `"2.5E+02"`.
! The number has at least one digit.
! It can have a sign, a decimal point and an exponent.
! The exponent letter is `E` or `D`, in upper or lower case.
!
! The string may have leading or trailing blanks.
! An empty or blank string gives `.FALSE.`.
! The function is elemental.
!
! @note
! The function does not check the range of a number. It also accepts a
! real number, which [[CharToNumber]] cannot store in an integer. The
! argument `stat` of [[CharToNumber]] reports both cases.
! @endnote
!
! Changes:
!   - 2026-12-12: Accepts blanks at both ends, a sign, a decimal point and
!     an exponent. It is also elemental.
!
! Returns:
!   bool : LOGICAL - `.TRUE.` if `char_str` holds a number
!
! Examples
!
! - [test 1](|base|ApproxUtility/examples/IsNumeric_test_1.F90)
! - [test 2](|base|ApproxUtility/examples/IsNumeric_test_2.F90)
!   with signs, decimal points, exponents and blanks
!
! See also: [[CharToNumber]]

INTERFACE
  MODULE PURE ELEMENTAL FUNCTION isNumeric(char_str) RESULT(bool)
    CHARACTER(*), INTENT(IN) :: char_str
    !! string to check
    LOGICAL(LGT) :: bool
    !! `.TRUE.` if `char_str` holds a number
  END FUNCTION isNumeric
END INTERFACE

END MODULE ApproxUtility

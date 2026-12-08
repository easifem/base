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
! date: 2021-08-22
! summary: Hashing utilities, an integer hash of a string.
!
! This module holds hashing utilities.
!
! - `StringToUID` converts a string into an integer. It uses the
!   polynomial rolling hash.

MODULE HashingUtility
USE GlobalData, ONLY: I4B, LGT, DFP
IMPLICIT NONE

PRIVATE
PUBLIC :: StringToUID

!----------------------------------------------------------------------------
!                                                       StringToUID@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-22
! summary: Returns an integer (a hash) for a given string.
!
! This function returns an integer for the string `charVar`. It uses the
! polynomial rolling hash.
!
! The same string always gives the same integer. A different order of the
! characters gives a different integer in general.
!
! Different strings can share one value. Such a clash is a collision.
!
! @warning
! Do not use the result as a guaranteed unique identifier.
! @endwarning
!
! The function follows these rules.
!
! - The function reads the first `LEN_TRIM(charVar)` characters. It skips
!   trailing blanks. Leading blanks count as part of the string.
! - An empty string, or a string of blanks, gives 0.
! - The weight of a character `c` is `ICHAR(c) - ICHAR('A') + 1`. Thus
!   `A` to `Z` have the weights 1 to 26, and `a` to `z` have the weights
!   33 to 58.
! - Characters with a code below `ICHAR('A')` have a zero or negative
!   weight. Digits, `*`, `-` and blank are examples.
! - For a string of letters, the result is in the range $[0, m)$.
!
! @note
! `MOD` keeps the sign of its first argument. The result is therefore
! negative for some strings, for example `x**2`.
! @endnote
!
! The parameters are $p = 53$ and $m = 1000009$.
! For more details, see https://cp-algorithms.com/string/string-hashing.html
!
! Returns:
!   ans : INTEGER(I4B) - hash of `charVar`
!
! Formula:
!   Let $n$ be `LEN_TRIM(charVar)`. Let $c_i$ be the weight of the
!   $i$-th character. Then
!
!   $$\mathrm{ans} \equiv \sum_{i=1}^{n} c_i\, p^{\,i-1} \pmod{m}$$
!
!   The result lies in $(-m, m)$. Strings of letters give the remainder in
!   $[0, m)$. Other strings can give this remainder minus $m$.
!
!   The function adds the terms one by one. It takes the remainder after
!   each addition, so no integer overflow occurs.
!
! Examples
!
! - [test 1](|base|Utility/examples/StringToUID_test_1.F90)
! - [test 2](|base|Utility/examples/StringToUID_test_2.F90)
! - [test 3](|base|Utility/examples/StringToUID_test_3.F90)
! - [test 4](|base|Utility/examples/StringToUID_test_4.F90)

INTERFACE StringToUID
  MODULE PURE FUNCTION StringToUID_PolyRoll(charVar) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: charVar
    !! the string to hash
    INTEGER(I4B) :: ans
    !! hash of `charVar`
  END FUNCTION StringToUID_PolyRoll
END INTERFACE StringToUID

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HashingUtility

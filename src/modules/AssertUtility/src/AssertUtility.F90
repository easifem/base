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

MODULE AssertUtility
USE GlobalData, ONLY: I4B, DFP
IMPLICIT NONE
PRIVATE
PUBLIC :: ASSERT
PUBLIC :: ASSERT_EQ

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns `n1` if `n1` and `n2` are equal, else stops the program.
!
! Compares two integers, often array sizes.
! If they are equal, the function returns `n1`.
! If they differ, it prints an error message with both values and stops.
! The message starts with `string`.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! returns `n1` without a check. The function stops with `ERROR STOP`,
! so the exit status of the program is not 0.
! @endnote
!
! Changes:
!   - 2026-12-12: `ans` is also set in release builds on a mismatch
!   - 2026-12-12: The error message contains `string`
!
! Returns:
!   ans : INTEGER(I4B) - the common value `n1`
!
! Examples
!
! - [test 1](|base|AssertUtility/examples/Assert_Eq_test_1.F90)
! - [test 5](|base|AssertUtility/examples/Assert_Eq_test_5.F90)
!   exit status after an error
! - [test 6](|base|AssertUtility/examples/Assert_Eq_test_6.F90)
!   result on a mismatch
! - [test 7](|base|AssertUtility/examples/Assert_Eq_test_7.F90)
!   error message
!
! See also: [[assert_eq3]], [[assert_eq4]], [[assert_eqn]]
INTERFACE ASSERT_EQ
  MODULE FUNCTION assert_eq2(n1, n2, string) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! values to compare
    CHARACTER(*), INTENT(IN) :: string
    !! start of the error message, usually the name of the caller
    INTEGER(I4B) :: ans
    !! the common value `n1`
  END FUNCTION assert_eq2
END INTERFACE ASSERT_EQ

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns `n1` if `n1`, `n2` and `n3` are equal, else stops.
!
! Compares three integers, often array sizes.
! If all are equal, the function returns `n1`.
! If any differ, it prints an error message with the three values and
! stops.
! The message starts with `string`.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! returns `n1` without a check. The function stops with `ERROR STOP`,
! so the exit status of the program is not 0.
! @endnote
!
! Changes:
!   - 2026-12-12: `ans` is also set in release builds on a mismatch
!   - 2026-12-12: The error message contains `string`
!
! Returns:
!   ans : INTEGER(I4B) - the common value `n1`
!
! Examples
!
! - [test 2](|base|AssertUtility/examples/Assert_Eq_test_2.F90)
!
! See also: [[assert_eq2]], [[assert_eq4]], [[assert_eqn]]
INTERFACE ASSERT_EQ
  MODULE FUNCTION assert_eq3(n1, n2, n3, string) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1, n2, n3
    !! values to compare
    CHARACTER(*), INTENT(IN) :: string
    !! start of the error message, usually the name of the caller
    INTEGER(I4B) :: ans
    !! the common value `n1`
  END FUNCTION assert_eq3
END INTERFACE ASSERT_EQ

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns `n1` if `n1` to `n4` are equal, else stops.
!
! Compares four integers, often array sizes.
! If all are equal, the function returns `n1`.
! If any differ, it prints an error message with the four values and
! stops.
! The message starts with `string`.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! returns `n1` without a check. The function stops with `ERROR STOP`,
! so the exit status of the program is not 0.
! @endnote
!
! Changes:
!   - 2026-12-12: `ans` is also set in release builds on a mismatch
!   - 2026-12-12: The error message contains `string`
!
! Returns:
!   ans : INTEGER(I4B) - the common value `n1`
!
! Examples
!
! - [test 3](|base|AssertUtility/examples/Assert_Eq_test_3.F90)
!
! See also: [[assert_eq2]], [[assert_eq3]], [[assert_eqn]]
INTERFACE ASSERT_EQ
  MODULE FUNCTION assert_eq4(n1, n2, n3, n4, string) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1, n2, n3, n4
    !! values to compare
    CHARACTER(*), INTENT(IN) :: string
    !! start of the error message, usually the name of the caller
    INTEGER(I4B) :: ans
    !! the common value `n1`
  END FUNCTION assert_eq4
END INTERFACE ASSERT_EQ

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns `nn(1)` if all entries of `nn` are equal, else stops.
!
! Compares all entries of an integer vector.
! If all are equal, the function returns `nn(1)`.
! If any differ, it prints an error message and stops.
! The message lists the values. It starts with `string`.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! returns `nn(1)` without a check. The function stops with `ERROR STOP`,
! so the exit status of the program is not 0.
! @endnote
!
! @warning
! `nn` must have at least one entry. If `nn` is empty, a debug build
! prints an error message and stops. A release build returns 0.
! @endwarning
!
! Changes:
!   - 2026-12-12: `ans` is also set in release builds on a mismatch
!   - 2026-12-12: The error message contains `string`
!   - 2026-12-12: An empty `nn` is an error
!
! Returns:
!   ans : INTEGER(I4B) - the common value `nn(1)`
!
! Examples
!
! - [test 4](|base|AssertUtility/examples/Assert_Eq_test_4.F90)
! - [test 8](|base|AssertUtility/examples/Assert_Eq_test_8.F90)
!   empty vector
!
! See also: [[assert_eq2]], [[assert_eq3]], [[assert_eq4]]
INTERFACE ASSERT_EQ
  MODULE FUNCTION assert_eqn(nn, string) RESULT(ans)
    INTEGER(I4B), DIMENSION(:), INTENT(IN) :: nn
    !! values to compare
    CHARACTER(*), INTENT(IN) :: string
    !! start of the error message, usually the name of the caller
    INTEGER(I4B) :: ans
    !! the common value `nn(1)`
  END FUNCTION assert_eqn
END INTERFACE ASSERT_EQ

!----------------------------------------------------------------------------
!                                                              Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if a rank-2 array has a shape other than `s`.
!
! Compares the shape of `mat` with `s`.
! If the shapes differ, it prints `msg` with the file, line and routine
! name, and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! Examples
!
! - [test 1](|base|AssertUtility/examples/Assert_test_1.F90)
! - [test 7](|base|AssertUtility/examples/Assert_test_7.F90)
!
! See also: [[assert_shape_3]], [[assert_shape_4]], [[assert_2]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_shape_2(mat, s, msg, file, line, routine)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! array to check
    INTEGER(I4B), INTENT(IN) :: s(2)
    !! expected shape of `mat`
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_shape_2
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if a rank-3 array has a shape other than `s`.
!
! Compares the shape of `mat` with `s`.
! If the shapes differ, it prints `msg` with the file, line and routine
! name, and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! Examples
!
! - [test 2](|base|AssertUtility/examples/Assert_test_2.F90)
! - [test 7](|base|AssertUtility/examples/Assert_test_7.F90)
!
! See also: [[assert_shape_2]], [[assert_shape_4]], [[assert_3]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_shape_3(Mat, s, msg, file, line, routine)
    REAL(DFP), INTENT(IN) :: mat(:, :, :)
    !! array to check
    INTEGER(I4B), INTENT(IN) :: s(3)
    !! expected shape of `mat`
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_shape_3
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if a rank-4 array has a shape other than `s`.
!
! Compares the shape of `mat` with `s`.
! If the shapes differ, it prints `msg` with the file, line and routine
! name, and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! Examples
!
! - [test 3](|base|AssertUtility/examples/Assert_test_3.F90)
! - [test 7](|base|AssertUtility/examples/Assert_test_7.F90)
!
! See also: [[assert_shape_2]], [[assert_shape_3]], [[assert_4]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_shape_4(mat, s, msg, file, line, routine)
    REAL(DFP), INTENT(IN) :: mat(:, :, :, :)
    !! array to check
    INTEGER(I4B), INTENT(IN) :: s(4)
    !! expected shape of `mat`
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_shape_4
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if `n1` and `n2` are not equal.
!
! Compares the integers `n1` and `n2`.
! If they differ, it prints `msg` with the file, line and routine name,
! and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! Examples
!
! - [test 4](|base|AssertUtility/examples/Assert_test_4.F90)
! - [test 6](|base|AssertUtility/examples/Assert_test_6.F90)
! - [test 8](|base|AssertUtility/examples/Assert_test_8.F90)
!   exit status after an error
!
! See also: [[assert_3]], [[assert_4]], [[assert_shape_2]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_2(n1, n2, msg, file, line, routine)
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! integers to compare
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_2
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if `n1`, `n2` and `n3` are not all equal.
!
! Compares the integers `n1`, `n2` and `n3`.
! If they are not all equal, it prints `msg` with the file, line and
! routine name, and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! Examples
!
! - [test 4](|base|AssertUtility/examples/Assert_test_4.F90)
! - [test 6](|base|AssertUtility/examples/Assert_test_6.F90)
!
! See also: [[assert_2]], [[assert_4]], [[assert_shape_3]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_3(n1, n2, n3, msg, file, line, routine)
    INTEGER(I4B), INTENT(IN) :: n1, n2, n3
    !! integers to compare
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_3
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if `n1` to `n4` are not all equal.
!
! Compares the integers `n1`, `n2`, `n3` and `n4`.
! If they are not all equal, it prints `msg` with the file, line and
! routine name, and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! Examples
!
! - [test 4](|base|AssertUtility/examples/Assert_test_4.F90)
! - [test 6](|base|AssertUtility/examples/Assert_test_6.F90)
!
! See also: [[assert_2]], [[assert_3]], [[assert_shape_4]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_4(n1, n2, n3, n4, msg, file, line, routine)
    INTEGER(I4B), INTENT(IN) :: n1, n2, n3, n4
    !! integers to compare
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_4
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!                                                             Assert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Stops the program if the entries of `nn` are not all equal.
!
! Compares every entry of the integer array `nn` with `nn(1)`.
! If any entry differs, it prints `msg` with the file, line and
! routine name, and stops.
!
! @note
! The check runs only in a debug build (`DEBUG_VER`). A release build
! does nothing. The routine stops with `ERROR STOP`, so the exit status
! of the program is not 0.
! @endnote
!
! @note
! An empty `nn` passes the check.
! @endnote
!
! Changes:
!   - 2026-12-12: `nn` can be empty
!
! Examples
!
! - [test 5](|base|AssertUtility/examples/Assert_test_5.F90)
! - [test 9](|base|AssertUtility/examples/Assert_test_9.F90)
!   empty vector
!
! See also: [[assert_2]], [[assert_3]], [[assert_4]]
INTERFACE ASSERT
  MODULE SUBROUTINE assert_n(nn, msg, file, line, routine)
    INTEGER(I4B), DIMENSION(:), INTENT(IN) :: nn
    !! integers to compare, can be empty
    INTEGER(I4B), INTENT(IN) :: line
    !! line number of the call, usually `__LINE__`
    CHARACTER(*), INTENT(IN) :: msg, file, routine
    !! `msg` is the error message, `file` is the source file of the call,
    !! `routine` is the name of the calling routine
  END SUBROUTINE assert_n
END INTERFACE ASSERT

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AssertUtility

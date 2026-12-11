! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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
! date: 2026-07-14
! summary: Convert convergence options between names and integer codes
!
! This module converts the options of the convergence test of an iterative
! solver between names and integer codes.
! It covers three options.
!
! - The convergence type: relative, absolute or both.
! - The quantity to test, `convergenceIn`: residual, solution or both.
! - The norm type: L1, L2 or infinity.
!
! Each option has three functions.
! The `ToInt` function turns a name into its integer code.
! The `ToChar` function turns a code into a `CHARACTER` name.
! The `ToString` function does the same and returns a `String`.
! The integer codes are the components of `TypeConvergenceOpt`.
!
! @note
! All three options use the codes 1, 2 and 3.
! The functions cannot detect a code of the wrong option.
! @endnote

MODULE ConvergenceOptUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: ConvergenceType_ToInt
PUBLIC :: ConvergenceType_ToChar
PUBLIC :: ConvergenceType_ToString
PUBLIC :: ConvergenceIn_ToInt
PUBLIC :: ConvergenceIn_ToChar
PUBLIC :: ConvergenceIn_ToString
PUBLIC :: NormType_ToInt
PUBLIC :: NormType_ToChar
PUBLIC :: NormType_ToString

!----------------------------------------------------------------------------
!                                                       ConvergenceType_ToInt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Integer code of a convergence type from its name
!
! Returns the integer code of a convergence type.
! The name is not case sensitive.
! Leading and trailing blanks do not matter.
!
! | name | value |
! |---|---|
! | RELATIVE | `TypeConvergenceOpt%relative` |
! | ABSOLUTE | `TypeConvergenceOpt%absolute` |
! | BOTH | `TypeConvergenceOpt%both` |
!
! @note
! An unknown name is an error in a debug build.
! In a release build the result is 0.
! @endnote
!
! Changes:
!   - 2026-12-11: ignores leading blanks, and an unknown name gives 0 in a
!     release build, easifem/base#891
!
! Returns:
!   ans : INTEGER(I4B) - `TypeConvergenceOpt%relative`, `%absolute` or
!     `%both`
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/ConvergenceType_ToInt_test_1.F90)
! - [test 2](|base|ConvergenceOpt/examples/ConvergenceType_ToInt_test_2.F90)
!   with leading blanks
!
! See also: [[ConvergenceType_ToChar]], [[ConvergenceType_ToString]]

INTERFACE
  MODULE FUNCTION ConvergenceType_ToInt(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the convergence type: RELATIVE, ABSOLUTE or BOTH, any case
    INTEGER(I4B) :: ans
    !! `TypeConvergenceOpt%relative`, `%absolute` or `%both`
  END FUNCTION ConvergenceType_ToInt
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ConvergenceType_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Name of a convergence type from its integer code
!
! Returns the name of a convergence type.
! It is the inverse of [[ConvergenceType_ToInt]].
! The names are "Relative", "Absolute" and "Both".
! If `isUpper` is true, the names are "RELATIVE", "ABSOLUTE" and "BOTH".
!
! @note
! An unknown code is an error in a debug build.
! In a release build the result is an empty string.
! @endnote
!
! Changes:
!   - 2026-12-11: an unknown code gives an empty string in a release build,
!     easifem/base#891
!   - 2026-12-11: renamed argument `name` to `code`, easifem/base#1022
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the convergence type
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/ConvergenceType_ToChar_test_1.F90)
!
! See also: [[ConvergenceType_ToInt]], [[ConvergenceType_ToString]]

INTERFACE
  MODULE FUNCTION ConvergenceType_ToChar(code, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! `TypeConvergenceOpt%relative`, `%absolute` or `%both`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, the name is in upper case; default false
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the convergence type
  END FUNCTION ConvergenceType_ToChar
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ConvergenceType_ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Name of a convergence type as a String
!
! Does the same as [[ConvergenceType_ToChar]], but returns a `String`.
!
! Changes:
!   - 2026-12-11: renamed argument `name` to `code`, easifem/base#1022
!
! Returns:
!   ans : String - name of the convergence type
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/ConvergenceType_ToString_test_1.F90)
!
! See also: [[ConvergenceType_ToChar]], [[ConvergenceType_ToInt]]

INTERFACE
  MODULE FUNCTION ConvergenceType_ToString(code, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! `TypeConvergenceOpt%relative`, `%absolute` or `%both`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, the name is in upper case; default false
    TYPE(String) :: ans
    !! name of the convergence type
  END FUNCTION ConvergenceType_ToString
END INTERFACE

!----------------------------------------------------------------------------
!                                                        ConvergenceIn_ToInt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Integer code of a convergenceIn value from its name
!
! Returns the integer code of the quantity to test for convergence.
! This is the `convergenceIn` option, for example in a toml file.
! The name is not case sensitive.
! Leading and trailing blanks do not matter.
!
! | name | value |
! |---|---|
! | RESIDUAL | `TypeConvergenceOpt%res` |
! | SOLUTION | `TypeConvergenceOpt%sol` |
! | BOTH | `TypeConvergenceOpt%both` |
!
! `TypeConvergenceOpt%both` is also the code of the convergence type
! "both" in [[ConvergenceType_ToInt]].
!
! @note
! An unknown name is an error in a debug build.
! In a release build the result is 0.
! @endnote
!
! Changes:
!   - 2026-11-17: returns `TypeConvergenceOpt%res` and `%sol` instead of
!     `%relative` and `%absolute` (same values), easifem/base#357
!   - 2026-12-11: ignores leading blanks, and an unknown name gives 0 in a
!     release build, easifem/base#891
!
! Returns:
!   ans : INTEGER(I4B) - `TypeConvergenceOpt%res`, `%sol` or `%both`
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/ConvergenceIn_ToInt_test_1.F90)
! - [test 2](|base|ConvergenceOpt/examples/ConvergenceIn_ToInt_test_2.F90)
!   with leading blanks
!
! See also: [[ConvergenceIn_ToChar]], [[ConvergenceIn_ToString]]

INTERFACE
  MODULE FUNCTION ConvergenceIn_ToInt(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of `convergenceIn`: RESIDUAL, SOLUTION or BOTH, any case
    INTEGER(I4B) :: ans
    !! `TypeConvergenceOpt%res`, `%sol` or `%both`
  END FUNCTION ConvergenceIn_ToInt
END INTERFACE

!----------------------------------------------------------------------------
!                                                       ConvergenceIn_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Name of a convergenceIn value from its integer code
!
! Returns the name of the quantity to test for convergence.
! It is the inverse of [[ConvergenceIn_ToInt]].
! The names are "Residual", "Solution" and "Both".
! If `isUpper` is true, the names are "RESIDUAL", "SOLUTION" and "BOTH".
!
! @note
! An unknown code is an error in a debug build.
! In a release build the result is an empty string.
! @endnote
!
! Changes:
!   - 2026-12-11: an unknown code gives an empty string in a release build,
!     easifem/base#891
!   - 2026-12-11: renamed argument `name` to `code`, easifem/base#1022
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the value
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/ConvergenceIn_ToChar_test_1.F90)
!
! See also: [[ConvergenceIn_ToInt]], [[ConvergenceIn_ToString]]

INTERFACE
  MODULE FUNCTION ConvergenceIn_ToChar(code, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! `TypeConvergenceOpt%res`, `%sol` or `%both`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, the name is in upper case; default false
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the value
  END FUNCTION ConvergenceIn_ToChar
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ConvergenceIn_ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Name of a convergenceIn value as a String
!
! Does the same as [[ConvergenceIn_ToChar]], but returns a `String`.
!
! Changes:
!   - 2026-12-11: renamed argument `name` to `code`, easifem/base#1022
!
! Returns:
!   ans : String - name of the value
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/ConvergenceIn_ToString_test_1.F90)
!
! See also: [[ConvergenceIn_ToChar]], [[ConvergenceIn_ToInt]]

INTERFACE
  MODULE FUNCTION ConvergenceIn_ToString(code, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! `TypeConvergenceOpt%res`, `%sol` or `%both`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, the name is in upper case; default false
    TYPE(String) :: ans
    !! name of the value
  END FUNCTION ConvergenceIn_ToString
END INTERFACE

!----------------------------------------------------------------------------
!                                                             NormType_ToInt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Integer code of a norm type from its name
!
! Returns the integer code of the norm that measures the error.
! The name is not case sensitive.
! Leading and trailing blanks do not matter.
!
! | name | value |
! |---|---|
! | L1 | `TypeConvergenceOpt%normL1` |
! | L2 | `TypeConvergenceOpt%normL2` |
! | INFINITY | `TypeConvergenceOpt%normInfinity` |
!
! @note
! An unknown name is an error in a debug build.
! In a release build the result is 0.
! @endnote
!
! Changes:
!   - 2026-12-11: ignores leading blanks, and an unknown name gives 0 in a
!     release build, easifem/base#891
!
! Returns:
!   ans : INTEGER(I4B) - `TypeConvergenceOpt%normL1`, `%normL2` or
!     `%normInfinity`
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/NormType_ToInt_test_1.F90)
! - [test 2](|base|ConvergenceOpt/examples/NormType_ToInt_test_2.F90)
!   with leading blanks
!
! See also: [[NormType_ToChar]], [[NormType_ToString]]

INTERFACE
  MODULE FUNCTION NormType_ToInt(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the norm type: L1, L2 or INFINITY, any case
    INTEGER(I4B) :: ans
    !! `TypeConvergenceOpt%normL1`, `%normL2` or `%normInfinity`
  END FUNCTION NormType_ToInt
END INTERFACE

!----------------------------------------------------------------------------
!                                                            NormType_ToChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Name of a norm type from its integer code
!
! Returns the name of a norm type.
! It is the inverse of [[NormType_ToInt]].
! The names are "L1", "L2" and "Infinity".
! If `isUpper` is true, the last name is "INFINITY".
! The names "L1" and "L2" do not change.
!
! @note
! An unknown code is an error in a debug build.
! In a release build the result is an empty string.
! @endnote
!
! Changes:
!   - 2026-12-11: an unknown code gives an empty string in a release build,
!     easifem/base#891
!   - 2026-12-11: renamed argument `name` to `code`, easifem/base#1022
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the norm type
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/NormType_ToChar_test_1.F90)
!
! See also: [[NormType_ToInt]], [[NormType_ToString]]

INTERFACE
  MODULE FUNCTION NormType_ToChar(code, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! `TypeConvergenceOpt%normL1`, `%normL2` or `%normInfinity`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, "Infinity" becomes "INFINITY"; default false
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the norm type
  END FUNCTION NormType_ToChar
END INTERFACE

!----------------------------------------------------------------------------
!                                                           NormType_ToString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Name of a norm type as a String
!
! Does the same as [[NormType_ToChar]], but returns a `String`.
!
! Changes:
!   - 2026-12-11: renamed argument `name` to `code`, easifem/base#1022
!
! Returns:
!   ans : String - name of the norm type
!
! Examples
!
! - [test 1](|base|ConvergenceOpt/examples/NormType_ToString_test_1.F90)
!
! See also: [[NormType_ToChar]], [[NormType_ToInt]]

INTERFACE
  MODULE FUNCTION NormType_ToString(code, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! `TypeConvergenceOpt%normL1`, `%normL2` or `%normInfinity`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, "Infinity" becomes "INFINITY"; default false
    TYPE(String) :: ans
    !! name of the norm type
  END FUNCTION NormType_ToString
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ConvergenceOptUtility

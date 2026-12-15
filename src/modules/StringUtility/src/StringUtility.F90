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
! date: 2021-09-05
! summary: Routines for character strings and file paths.
!
! This module has routines for `CHARACTER(*)` strings and file paths.
!
! - Case conversion: `UpperCase`, `ToUpperCase`, `LowerCase`,
!   `ToLowerCase`. Only the ASCII letters `a-z` and `A-Z` change.
! - Tests: `IsWhiteChar`, `IsBlank`, `IsPresent`.
! - Search and replace: `NumMatchStr`, `StrFind`, `FindReplace`.
! - Fields: `NumStrings`, `GetField`. `NumStrings` counts words separated
!   by blanks. For `GetField`, commas separate fields too.
! - File names: `GetPath`, `GetFileName`, `GetFileNameExt`,
!   `GetFileParts`, `GetExtension`, `SlashRep`.
! - Paths: `PathJoin`, `PathBase`, `PathDir`.
! - `DEALLOCATE` for an allocatable vector of `String`.
!
! The file separator is `CHAR_SLASH` from `GlobalData`. It is `/` on
! `macOS` and Linux. It is a backslash when `WIN32` is defined.
!
! Unless stated otherwise, a routine works on the full length of the
! actual argument, including trailing blanks. Pass `TRIM(chars)` to
! drop the trailing blanks.
!
! Several routines come from the `IO_Strings` module of Futility
! (https://github.com/CASL/Futility).

MODULE StringUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String

IMPLICIT NONE

PRIVATE

PUBLIC :: FindReplace
PUBLIC :: GetFileParts
PUBLIC :: GetPath
PUBLIC :: GetFileName
PUBLIC :: GetFileNameExt
PUBLIC :: GetExtension
PUBLIC :: GetField
PUBLIC :: LowerCase
PUBLIC :: ToLowerCase
PUBLIC :: IsWhiteChar
PUBLIC :: IsBlank
PUBLIC :: NumStrings
PUBLIC :: NumMatchStr
PUBLIC :: IsPresent
PUBLIC :: StrFind
PUBLIC :: SlashRep
PUBLIC :: ToUpperCase
PUBLIC :: UpperCase

PUBLIC :: PathJoin
PUBLIC :: PathBase
PUBLIC :: PathDir
PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-24
! summary: Deallocate a vector of String.
!
! Sets every entry of `obj` to an empty string.
! Then it deallocates `obj`.
!
! If `obj` is not allocated, it does nothing.
! You can call it more than once.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE StringVectorDeallocate(obj)
    TYPE(String), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector to deallocate, not allocated on return
  END SUBROUTINE StringVectorDeallocate
END INTERFACE

INTERFACE DEALLOCATE
  MODULE PROCEDURE StringVectorDeallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                                 PathBase
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Returns the last element of a path.
!
! Returns the last element of `path`, like `path.Base` in Go.
!
! - It ignores trailing blanks of `path`.
! - It removes trailing slashes before it looks for the last element.
! - A blank path gives `"."`.
! - A path made only of slashes gives `"/"`.
! - A path without a slash gives the same path.
!
! The separator is `/`. On Windows, `\` is a separator as well.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the last element of `path`
!
! Examples
!
! - [test 1](|base|StringUtility/examples/PathBase_test_1.F90)
!
! See also: [[PathDir]], [[PathJoin]]

INTERFACE
  MODULE PURE FUNCTION PathBase(path) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: path
    !! the path, trailing blanks do not matter
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! last element of `path`
  END FUNCTION PathBase
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    PathJoin
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Join two paths with the file separator.
!
! Joins `path1` and `path2` with exactly one separator between them.
!
! - It removes trailing blanks of both arguments.
! - It merges the slashes at the end of `path1` and at the start of
!   `path2` into one. `PathJoin("a/", "/b")` gives `"a/b"`.
! - It keeps a root `"/"`. `PathJoin("/", "b")` gives `"/b"`.
! - It skips an empty argument. `PathJoin("", "b")` gives `"b"`.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the joined path
!
! Examples
!
! - [test 1](|base|StringUtility/examples/PathJoin_test_1.F90)
!
! See also: [[PathBase]], [[PathDir]]

INTERFACE PathJoin
  MODULE PURE FUNCTION PathJoin1(path1, path2) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: path1
    !! the first path, without its trailing blanks
    CHARACTER(*), INTENT(IN) :: path2
    !! the second path, without its trailing blanks
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! the joined path
  END FUNCTION PathJoin1
END INTERFACE PathJoin

!----------------------------------------------------------------------------
!                                                                    PathJoin
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Join a vector of String with the file separator.
!
! Joins the parts in `paths` from left to right.
! It joins each pair as `PathJoin(path1, path2)` does.
!
! - `["a", "b"]` gives `"a/b"`.
! - For an absolute path, start the first part with a slash. For
!   example, use `["/a", "b"]`.
! - It merges the slashes between two parts into one.
! - It removes trailing blanks of each part.
! - It skips empty parts.
! - A vector of size 0 gives an empty string.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the joined path
!
! Changes:
!   - 2026-12-12: The trailing blanks of each part are removed.
!
! Examples
!
! - [test 2](|base|StringUtility/examples/PathJoin_test_2.F90)
! - [test 3](|base|StringUtility/examples/PathJoin_test_3.F90)
!   with trailing blanks
!
! See also: [[PathJoin1]]

INTERFACE PathJoin
  MODULE PURE FUNCTION PathJoin2(paths) RESULT(ans)
    TYPE(String), INTENT(IN) :: paths(:)
    !! the parts of the path
    CHARACTER(LEN=:), ALLOCATABLE :: ans
    !! the joined path
  END FUNCTION PathJoin2
END INTERFACE PathJoin

!----------------------------------------------------------------------------
!                                                                   PathDir
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Returns all but the last element of a path.
!
! Returns the directory part of `path`, like `dirname` in POSIX.
!
! - It ignores trailing blanks of `path`.
! - It removes the trailing slashes, drops the last element, and then
!   removes the trailing slashes of the rest. For example, `"a/"` gives
!   `"."`.
! - A blank path gives `"."`.
! - A path without a slash gives `"."`.
! - A path made only of slashes gives `"/"`.
! - A path of the form `"/name"` gives `"/"`.
! - In any other case, the result does not end with a slash.
!
! The separator is `/`. On Windows, `\` is a separator as well.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the directory part of `path`
!
! Examples
!
! - [test 1](|base|StringUtility/examples/PathDir_test_1.F90)
! - [test 2](|base|StringUtility/examples/PathDir_test_2.F90)
!
! See also: [[PathBase]], [[PathJoin]]

INTERFACE
  MODULE PURE FUNCTION PathDir(path) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: path
    !! the path, trailing blanks do not matter
    CHARACTER(:), ALLOCATABLE :: ans
    !! directory part of `path`
  END FUNCTION PathDir
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   GetPath
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Returns the directory part of a file name.
!
! Returns the part of `chars` up to and including the last slash.
! It first replaces backslashes by the file separator, as `SlashRep`
! does.
!
! - If `chars` has no slash, `path` is blank.
! - The result keeps the trailing slash. `PathDir` removes it.
! - `path` is padded with blanks. If it is too short, the result is cut.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/GetPath_test_1.F90)
!
! See also: [[PathDir]], [[SlashRep]]

INTERFACE GetPath
  MODULE PURE SUBROUTINE GetPath_chars(chars, path)
    CHARACTER(*), INTENT(IN) :: chars
    !! the file name
    CHARACTER(*), INTENT(OUT) :: path
    !! directory part of `chars`, ending with a slash
  END SUBROUTINE GetPath_chars
END INTERFACE GetPath

!----------------------------------------------------------------------------
!                                                                 UpperCase
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns an upper case copy of a string.
!
! Returns a copy of `chars` with the letters `a-z` changed to `A-Z`.
! Other characters stay as they are.
!
! The result has the same length as `chars`.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - upper case copy of `chars`
!
! Examples
!
! - [test 1](|base|StringUtility/examples/UpperCase_test_1.F90)
!
! See also: [[ToUpperCase]], [[LowerCase]]

INTERFACE UpperCase
  MODULE PURE FUNCTION UpperCase_char(chars) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: chars
    !! the input string
    CHARACTER(len=:), ALLOCATABLE :: ans
    !! upper case copy, `LEN(ans) = LEN(chars)`
  END FUNCTION UpperCase_char
END INTERFACE UpperCase

!----------------------------------------------------------------------------
!                                                               ToUpperCase
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Converts a string to upper case in place.
!
! Changes the letters `a-z` in `chars` to `A-Z`.
! Other characters stay as they are.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/ToUpperCase_test_1.F90)
!
! See also: [[UpperCase]], [[ToLowerCase]]

INTERFACE ToUpperCase
  MODULE PURE SUBROUTINE ToUpperCase_Char(chars)
    CHARACTER(*), INTENT(INOUT) :: chars
    !! the string to convert, upper case on return
  END SUBROUTINE ToUpperCase_Char
END INTERFACE ToUpperCase

!----------------------------------------------------------------------------
!                                                                 LowerCase
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns a lower case copy of a string.
!
! Returns a copy of `chars` with the letters `A-Z` changed to `a-z`.
! Other characters stay as they are.
!
! The result has the same length as `chars`.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - lower case copy of `chars`
!
! Examples
!
! - [test 1](|base|StringUtility/examples/LowerCase_test_1.F90)
!
! See also: [[ToLowerCase]], [[UpperCase]]

INTERFACE LowerCase
  MODULE PURE FUNCTION LowerCase_char(chars) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: chars
    !! the input string
    CHARACTER(:), ALLOCATABLE :: ans
    !! lower case copy, `LEN(ans) = LEN(chars)`
  END FUNCTION LowerCase_char
END INTERFACE LowerCase

!----------------------------------------------------------------------------
!                                                               ToLowerCase
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Converts a string to lower case in place.
!
! Changes the letters `A-Z` in `chars` to `a-z`.
! Other characters stay as they are.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/ToLowerCase_test_1.F90)
!
! See also: [[LowerCase]], [[ToUpperCase]]

INTERFACE ToLowerCase
  MODULE PURE SUBROUTINE ToLowerCase_Char(chars)
    CHARACTER(*), INTENT(INOUT) :: chars
    !! the string to convert, lower case on return
  END SUBROUTINE ToLowerCase_Char
END INTERFACE ToLowerCase

!----------------------------------------------------------------------------
!                                                               IsWhiteChar
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns true if a character is a blank or a tab.
!
! Returns `.TRUE.` if `char` is a blank (ASCII 32) or a horizontal tab
! (ASCII 9). Other characters, such as a new line, give `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a blank or a tab
!
! Examples
!
! - [test 1](|base|StringUtility/examples/IsWhiteChar_test_1.F90)
!
! See also: [[IsBlank]]

INTERFACE IsWhiteChar
  MODULE PURE FUNCTION IsWhiteChar_char(char) RESULT(Ans)
    CHARACTER(1), INTENT(IN) :: char
    !! the character to test
    LOGICAL(LGT) :: ans
    !! `.TRUE.` for a blank or a tab
  END FUNCTION IsWhiteChar_char
END INTERFACE IsWhiteChar

!----------------------------------------------------------------------------
!                                                                   IsBlank
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns true if a string has only blanks and tabs.
!
! Returns `.TRUE.` if every character of `chars` is a blank or a tab.
! An empty string is blank.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `chars` is blank
!
! Examples
!
! - [test 1](|base|StringUtility/examples/IsBlank_test_1.F90)
!
! See also: [[IsWhiteChar]]

INTERFACE IsBlank
  MODULE PURE FUNCTION IsBlank_chars(chars) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: chars
    !! the string
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `chars` is blank
  END FUNCTION IsBlank_chars
END INTERFACE IsBlank

!----------------------------------------------------------------------------
!                                                                NumStrings
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns the number of blank separated words in a string.
!
! Returns the number of substrings of `chars` that blanks or tabs
! separate. Trailing blanks do not count.
!
! - A comma is not a separator, so `"a, b"` has two words.
! - A quoted substring (`'...'` or `"..."`) counts as one word, even if
!   it has blanks.
! - Inside a quoted substring, the other kind of quote is normal text.
!   A doubled quote, as in `'it''s'`, is also text.
! - A list-directed repeat count `r*value` counts as `r` words. So
!   `"a 2*b c"` has 4 words, and so has `"3*a b"`. The value can be a
!   quoted substring, so `"2*'x' b"` has 3 words.
! - The repeat count must be a positive integer without a sign. Otherwise
!   the word counts once, as in `"a 0*b"` or `"a -3*b"`.
! - If a quoted substring that starts with `'` has no end, the result is
!   -1. If it starts with `"`, the result is -2.
!
! Changes:
!   - 2026-12-12: Doubled quotes and quotes inside the other kind of
!     quotes are text. Text next to a quoted substring is the same word.
!   - 2026-12-12: Only a positive integer before `*` is a repeat count.
!   - 2026-12-12: A repeated quoted substring has no extra word.
!
! Returns:
!   ans : INTEGER(I4B) - number of words, or -1 or -2
!
! Examples
!
! - [test 1](|base|StringUtility/examples/NumStrings_test_1.F90)
! - [test 2](|base|StringUtility/examples/NumStrings_test_2.F90)
! - [test 3](|base|StringUtility/examples/NumStrings_test_3.F90)
!   with words that are not a repeat count
! - [test 4](|base|StringUtility/examples/NumStrings_test_4.F90)
!   with repeated quoted substrings
! - [test 5](|base|StringUtility/examples/NumStrings_test_5.F90)
!   with quotes inside quotes
!
! See also: [[GetField]]

INTERFACE NumStrings
  MODULE PURE FUNCTION NumStrings_chars(chars) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: chars
    !! the string
    INTEGER(I4B) :: ans
    !! number of words, -1 or -2 for an unmatched quote
  END FUNCTION NumStrings_chars
END INTERFACE NumStrings

!----------------------------------------------------------------------------
!                                                               NumMatchStr
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns the number of times a pattern occurs in a string.
!
! Counts every position `i` where `chars(i:i+LEN(pattern)-1)` equals
! `pattern`.
!
! - Overlapping matches count, so `"aaaa"` has 3 matches of `"aa"`.
! - Trailing blanks of `chars` and `pattern` take part in the search.
!   Use `TRIM` to ignore them.
! - The search is case sensitive.
! - An empty `pattern` has no match, so the result is 0.
!
! Returns:
!   ans : INTEGER(I4B) - number of matches
!
! Examples
!
! - [test 1](|base|StringUtility/examples/NumMatchStr_test_1.F90)
! - [test 2](|base|StringUtility/examples/NumMatchStr_test_2.F90)
!
! See also: [[StrFind]], [[isPresent]]

INTERFACE numMatchStr
  MODULE PURE FUNCTION numMatchStr_chars(chars, pattern) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: chars
    !! the string to search
    CHARACTER(*), INTENT(IN) :: pattern
    !! the pattern to find
    INTEGER(I4B) :: ans
    !! number of matches
  END FUNCTION numMatchStr_chars
END INTERFACE numMatchStr

!----------------------------------------------------------------------------
!                                                                 IsPresent
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns true if a pattern is found in a string.
!
! Returns `.TRUE.` if `pattern` is a substring of `chars`. The search
! is case sensitive. If `chars` or `pattern` is empty, the result is
! `.FALSE.`.
!
! @note
! Trailing blanks are part of both strings. Pass trimmed strings to
! ignore them.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `pattern` occurs in `chars`
!
! Examples
!
! - [test 1](|base|StringUtility/examples/IsPresent_test_1.F90)
!
! See also: [[NumMatchStr]]

INTERFACE isPresent
  MODULE PURE FUNCTION isPresent_chars(chars, pattern) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: chars
    !! the string to search
    CHARACTER(*), INTENT(IN) :: pattern
    !! the pattern to find
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `pattern` occurs in `chars`
  END FUNCTION isPresent_chars
END INTERFACE isPresent

!----------------------------------------------------------------------------
!                                                                   StrFind
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Returns the indices where a pattern starts in a string.
!
! Returns, in increasing order, every index `i` where `pattern` starts
! in `chars`. The matches are the same as in [[NumMatchStr]]. They
! include overlapping matches and trailing blanks.
!
! `indices` is always allocated on return. If there is no match, or
! `pattern` is empty, it has size 0.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/StrFind_test_1.F90)
!
! See also: [[NumMatchStr]]

INTERFACE StrFind
  MODULE PURE SUBROUTINE strFind_chars(chars, pattern, indices)
    CHARACTER(*), INTENT(IN) :: chars
    !! the string to search
    CHARACTER(*), INTENT(IN) :: pattern
    !! the pattern to find
    INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: indices(:)
    !! start index of each match
    !! `SIZE(indices) = NumMatchStr(chars, pattern)`
  END SUBROUTINE strFind_chars
END INTERFACE strFind

!----------------------------------------------------------------------------
!                                                               FindReplace
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-05
! summary: Replaces every match of a pattern in a string.
!
! Replaces every occurrence of `findp` in `chars` by `repp`, in place.
!
! - `repp` can be longer than `findp`, shorter, or empty.
! - Blanks at the start or end of `findp` and `repp` count as text.
! - The search runs from left to right and continues after each match.
!   Hence `"aa"` in `"aaa"` matches once.
! - An empty `findp` changes nothing.
!
! The new string must fit in `LEN(chars)`, without its trailing blanks.
! If it does not fit, `chars` stays unchanged and `isok` is `.FALSE.`.
! Otherwise `isok` is `.TRUE.`.
!
! @note
! The search stops at the last character of `chars` that is not a blank.
! So `findp` with a blank at its end does not match at the end of the
! text.
! @endnote
!
! @note
! [[NumMatchStr]] and [[StrFind]] also count overlapping matches. This
! routine does not.
! @endnote
!
! Changes:
!   - 2026-12-12: The trailing blanks of `chars` are not searched.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/FindReplace_test_1.F90)
! - [test 2](|base|StringUtility/examples/FindReplace_test_2.F90)
! - [test 3](|base|StringUtility/examples/FindReplace_test_3.F90)
!   with blanks in the pattern
!
! See also: [[NumMatchStr]], [[StrFind]]

INTERFACE FindReplace
  MODULE PURE SUBROUTINE FindReplace_chars(chars, findp, repp, isok)
    CHARACTER(*), INTENT(INOUT) :: chars
    !! string to change
    CHARACTER(*), INTENT(IN) :: findp
    !! pattern to find
    CHARACTER(*), INTENT(IN) :: repp
    !! text that replaces each match
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isok
    !! `.FALSE.` if the new string does not fit in `chars`
  END SUBROUTINE FindReplace_chars
END INTERFACE FindReplace

!----------------------------------------------------------------------------
!                                                                  GetField
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns the i-th field of a string.
!
! Returns the `i`-th field of `chars`. The routine reads it with a
! list-directed `READ`, so blanks, tabs and commas separate the fields.
! It drops the quotes around a quoted field.
!
! - A slash `/` does not end a field.
! - Between two commas without text, as in `"a,,b"`, there is an empty
!   field.
! - If `chars` has fewer than `i` fields, or `i < 1`, then `field` is an
!   empty string and `ierr` is `IOSTAT_END`.
! - If the `READ` fails for another reason, `field` is an empty string
!   and `ierr` is the `IOSTAT` of the `READ`.
!
! @note
! [[NumStrings]] counts words separated by blanks and tabs only. If
! `chars` has commas, the number of fields can be different.
! @endnote
!
! Changes:
!   - 2026-12-12: A backslash in the string stays a backslash.
!   - 2026-12-12: `NumStrings` no longer limits `i`. After an error,
!     `field` is always empty.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/GetField_test_1.F90)
! - [test 2](|base|StringUtility/examples/GetField_test_2.F90)
! - [test 3](|base|StringUtility/examples/GetField_test_3.F90)
!   with slashes and backslashes
! - [test 4](|base|StringUtility/examples/GetField_test_4.F90)
!   with commas
!
! See also: [[NumStrings]]

INTERFACE GetField
  MODULE PURE SUBROUTINE GetField_chars(i, chars, field, ierr)
    INTEGER(I4B), INTENT(IN) :: i
    !! field number, starting at 1
    CHARACTER(*), INTENT(IN) :: chars
    !! the string
    CHARACTER(:), ALLOCATABLE, INTENT(OUT) :: field
    !! the field, without trailing blanks
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: ierr
    !! 0 on success, `IOSTAT_END` if `i` is out of range
  END SUBROUTINE GetField_chars
END INTERFACE GetField

!----------------------------------------------------------------------------
!                                                                  SlashRep
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Replaces slashes by the file separator of the system.
!
! Changes the slashes of a file path in place to `CHAR_SLASH`, the file
! separator of the system. Only the first `LEN_TRIM(chars)` characters
! change.
!
! - On `macOS` and Linux, every backslash becomes `/`.
! - If you build with `WIN32`, every `/` becomes a backslash.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/SlashRep_test_1.F90)
!
! See also: [[GetPath]]

INTERFACE SlashRep
  MODULE PURE SUBROUTINE SlashRep_chars(chars)
    CHARACTER(*), INTENT(INOUT) :: chars
    !! file path, changed in place
  END SUBROUTINE SlashRep_chars
END INTERFACE SlashRep

!----------------------------------------------------------------------------
!                                                              GetFileParts
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-08
! summary: Returns the path, name and extension of a file name.
!
! Splits the file name `chars` into three parts.
!
! - `path` is everything up to and including the last separator. It is
!   blank if there is no separator.
! - `fname` is the text after the last separator, up to the last dot.
! - `ext` is the extension with its dot. It is blank if there is no
!   dot.
! - Dots at the start of the name belong to `fname`. So `".bashrc"` and
!   `".."` have no extension.
!
! For `"archive.tar.gz"` the parts are `""`, `"archive.tar"` and
! `".gz"`. The output arguments are blank padded. If one is too short,
! its text is cut. `fname` does not need room for the extension.
!
! Changes:
!   - 2026-12-12: A short `fname` no longer loses a part of the name that
!     fits.
!   - 2026-12-12: Dots at the start of the name do not start an extension.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/GetFileParts_test_1.F90)
! - [test 2](|base|StringUtility/examples/GetFileParts_test_2.F90)
!   with a short `fname`
! - [test 3](|base|StringUtility/examples/GetFileParts_test_3.F90)
!   with dots at the start of the name
!
! See also: [[GetPath]], [[GetFileName]], [[GetFileNameExt]]

INTERFACE GetFileParts
  MODULE PURE SUBROUTINE GetFileParts_chars(chars, path, fname, ext)
    CHARACTER(*), INTENT(IN) :: chars
    !! the file name
    CHARACTER(*), INTENT(OUT) :: path
    !! directory part, with the last separator
    CHARACTER(*), INTENT(OUT) :: fname
    !! name without the extension
    CHARACTER(*), INTENT(OUT) :: ext
    !! extension, with the dot
  END SUBROUTINE GetFileParts_chars
END INTERFACE GetFileParts

!----------------------------------------------------------------------------
!                                                               GetFileName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Returns the file name with its extension.
!
! Returns the part of `chars` after the last separator. The extension
! stays in the result. The routine first changes backslashes to
! `CHAR_SLASH`, as [[SlashRep]] does.
!
! - If `chars` has no separator, `fname` is `chars`.
! - If `chars` ends with a separator, `fname` is blank.
! - `fname` is padded with blanks. If it is too short, the result is cut.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/GetFileName_test_1.F90)
!
! See also: [[GetPath]], [[GetFileNameExt]], [[GetFileParts]]

INTERFACE GetFileName
  MODULE PURE SUBROUTINE GetFileName_chars(chars, fname)
    CHARACTER(*), INTENT(IN) :: chars
    !! the file name, with or without a directory
    CHARACTER(*), INTENT(OUT) :: fname
    !! the name after the last separator, with its extension
  END SUBROUTINE GetFileName_chars
END INTERFACE GetFileName

!----------------------------------------------------------------------------
!                                                            GetFileNameExt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Returns the extension of a file name, with the dot.
!
! Returns the extension of `chars`, with its dot. For example, the
! extension of `"a.txt"` is `".txt"`. The routine first changes
! backslashes to `CHAR_SLASH`, as [[SlashRep]] does.
!
! - The extension starts at the last dot of the last path element.
! - `"a.tar.gz"` gives `".gz"`.
! - A dot in a directory name does not count. `"dir.d/file"` gives a
!   blank `ext`.
! - Dots at the start of the name do not count. `".bashrc"` and `".."`
!   give a blank `ext`.
! - If there is no extension, `ext` is blank.
! - `ext` is padded with blanks. If it is too short, the result is cut.
!
! Use [[GetExtension]] to get the extension without the dot.
!
! Changes:
!   - 2026-12-12: Dots at the start of the name do not start an extension.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/GetFileNameExt_test_1.F90)
! - [test 2](|base|StringUtility/examples/GetFileNameExt_test_2.F90)
!   with dots at the start of the name
!
! See also: [[GetExtension]], [[GetFileName]], [[GetFileParts]]

INTERFACE GetFileNameExt
  MODULE PURE SUBROUTINE GetFileNameExt_chars(chars, ext)
    CHARACTER(*), INTENT(IN) :: chars
    !! the file name, with or without a directory
    CHARACTER(*), INTENT(OUT) :: ext
    !! the extension with its dot, blank if there is none
  END SUBROUTINE GetFileNameExt_chars
END INTERFACE GetFileNameExt

!----------------------------------------------------------------------------
!                                                              GetExtension
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Returns the text after the last dot of a file name.
!
! Returns the text after the last dot of the last element of `char`.
! The result has no dot. For example, `GetExtension("helloworld.F90")`
! gives `"F90"`.
!
! - It keeps the case. It does not change the result to lower case.
! - If the last element has no dot, the result is empty.
! - If the last element ends with a dot, the result is empty.
! - A dot in a directory name does not count. `"dir.d/file"` gives
!   `""`.
! - Dots at the start of the name do not count. `".bashrc"` and `".."`
!   give `""`.
! - It ignores trailing blanks of `char`.
!
! Returns:
!   ext : CHARACTER(:), ALLOCATABLE - text after the last dot
!
! Changes:
!   - 2026-12-12: Dots at the start of the name do not start an extension.
!
! Examples
!
! - [test 1](|base|StringUtility/examples/GetExtension_test_1.F90)
! - [test 2](|base|StringUtility/examples/GetExtension_test_2.F90)
! - [test 3](|base|StringUtility/examples/GetExtension_test_3.F90)
!   with dots at the start of the name
!
! See also: [[GetFileNameExt]]

INTERFACE GetExtension
  MODULE PURE FUNCTION GetExtension_chars(char) RESULT(ext)
    CHARACTER(*), INTENT(IN) :: char
    !! the file name, with or without a directory
    CHARACTER(:), ALLOCATABLE :: ext
    !! the extension without the dot, empty if there is none
  END FUNCTION GetExtension_chars
END INTERFACE GetExtension

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE StringUtility

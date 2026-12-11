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
! date: 2026-11-26
! summary: Converts numbers, text and arrays to Markdown text
!
! This module turns values into Markdown text.
! The generic function `MdEncode` accepts scalars, vectors, matrices
! and arrays up to rank 4.
! Vectors and matrices become Markdown tables.
! The functions return a `String`.
!
! The module also has helpers that write the tags of a React tab
! group: `React_StartTabs`, `React_EndTabs`, `React_StartTabItem`
! and `React_EndTabItem`.

MODULE MdEncode_Method
USE GlobalData, ONLY: CHAR_BLANK
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE
PUBLIC :: MdEncode
PUBLIC :: React_StartTabs
PUBLIC :: React_StartTabItem
PUBLIC :: React_EndTabs
PUBLIC :: React_EndTabItem

CHARACTER(3), PARAMETER :: avert = " | "
CHARACTER(2), PARAMETER :: ivert = "| "
CHARACTER(2), PARAMETER :: evert = " |"
CHARACTER(1), PARAMETER :: abr = CHAR_LF
CHARACTER(1), PARAMETER :: ablank = CHAR_BLANK
CHARACTER(5), PARAMETER :: adash = " --- "

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a scalar to text
!
! Returns the text form of a single value as a `String`.
! The value can be an integer, a real number, a `CHARACTER` or a
! `String`.
!
! For a `CHARACTER` or a `String` value, the function drops trailing
! blanks.
! For numbers, it uses the standard number-to-string conversion of
! EASIFEM.
!
! With the default settings, a real value has five significant digits
! and no trailing zeros.
! For example, 3.14159265 gives `3.1416`, 1.5 gives `1.5` and 0.0
! gives `0`.
!
! @note
! The function does not escape special characters.
! A vertical bar or a line feed in a text breaks a Markdown table.
! Escape them in the text before you use it as an entry or a header of
! a table.
! @endnote
!
! Changes:
!   - 2026-12-11: The function drops trailing blanks of a `String`
!
! Examples
!
! - [test 1](|base|MdEncode/examples/MdEncode_test_1.F90)
! - [test 11](|base|MdEncode/examples/MdEncode_test_11.F90)
!   with trailing blanks
!
! See also: [[MdEncode_Method:MdEncode2_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode_Int8(val) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val
    !! value to convert
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Int8

  MODULE FUNCTION MdEncode_Int16(val) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val
    !! value to convert
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Int16

  MODULE FUNCTION MdEncode_Int32(val) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val
    !! value to convert
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Int32

  MODULE FUNCTION MdEncode_Int64(val) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val
    !! value to convert
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Int64

  MODULE FUNCTION MdEncode_Real32(val) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: val
    !! value to convert
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Real32

  MODULE FUNCTION MdEncode_Real64(val) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: val
    !! value to convert
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Real64

  MODULE FUNCTION MdEncode_Char(val) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: val
    !! text to convert; the function drops trailing blanks
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_Char

  MODULE FUNCTION MdEncode_String(val) RESULT(ans)
    TYPE(String), INTENT(IN) :: val
    !! text to convert; the function drops trailing blanks
    TYPE(String) :: ans
    !! text of `val`
  END FUNCTION MdEncode_String
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a vector to a Markdown table with one row
!
! Returns a Markdown table that holds the entries of `val` in one row.
! The header row is empty.
! Each entry has the text form of the scalar [[MdEncode_Method:MdEncode]].
!
! The vector can be an integer, real or `String` vector.
! If `val` is empty, the result is an empty text.
!
! Changes:
!   - 2026-12-11: An empty vector gives an empty text
!
! Examples
!
! - [test 2](|base|MdEncode/examples/MdEncode_test_2.F90)
! - [test 10](|base|MdEncode/examples/MdEncode_test_10.F90)
!   with empty arrays
!
! See also: [[MdEncode_Method:MdEncode6_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode2_Int8(val) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_Int8

  MODULE FUNCTION MdEncode2_Int16(val) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_Int16

  MODULE FUNCTION MdEncode2_Int32(val) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_Int32

  MODULE FUNCTION MdEncode2_Int64(val) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_Int64

  MODULE FUNCTION MdEncode2_Real32(val) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_Real32

  MODULE FUNCTION MdEncode2_Real64(val) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_Real64

  MODULE FUNCTION MdEncode2_String(val) RESULT(ans)
    TYPE(String), INTENT(IN) :: val(:)
    !! vector to convert, one table column per entry
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode2_String
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a matrix to a Markdown table
!
! Returns a Markdown table of the matrix `val`.
! Row `i` of `val` becomes row `i` of the table.
! The header row is empty.
! Each entry has the text form of the scalar [[MdEncode_Method:MdEncode]].
!
! The matrix can be an integer, real or `String` matrix.
! If `val` has no columns, the result is an empty text.
!
! Changes:
!   - 2026-12-11: A matrix with no columns gives an empty text
!
! Examples
!
! - [test 2](|base|MdEncode/examples/MdEncode_test_2.F90)
! - [test 10](|base|MdEncode/examples/MdEncode_test_10.F90)
!   with empty arrays
!
! See also: [[MdEncode_Method:MdEncode7_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode3_Int8(val) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_Int8

  MODULE FUNCTION MdEncode3_Int16(val) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_Int16

  MODULE FUNCTION MdEncode3_Int32(val) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_Int32

  MODULE FUNCTION MdEncode3_Int64(val) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_Int64

  MODULE FUNCTION MdEncode3_Real32(val) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_Real32

  MODULE FUNCTION MdEncode3_Real64(val) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_Real64

  MODULE FUNCTION MdEncode3_String(val) RESULT(ans)
    TYPE(String), INTENT(IN) :: val(:, :)
    !! matrix to convert
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode3_String
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a rank 3 array to one Markdown table per slice
!
! Returns the text of a rank 3 array `val`.
! The text holds one section for each index `k` of the third
! dimension.
! Each section starts with the label `( :, :, k ) =`.
! A Markdown table of the matrix `val(:, :, k)` follows the label.
! A blank line ends each section.
!
! The array can be an integer, real or `String` array.
! If `val` has no slices, the result is an empty text.
!
! Changes:
!   - 2026-12-11: A blank line ends each section
!   - 2026-12-11: An array with no slices gives an empty text
!
! Examples
!
! - [test 3](|base|MdEncode/examples/MdEncode_test_3.F90)
! - [test 6](|base|MdEncode/examples/MdEncode_test_6.F90)
!   with the full text of two slices
! - [test 10](|base|MdEncode/examples/MdEncode_test_10.F90)
!   with empty arrays
!
! See also: [[MdEncode_Method:MdEncode3_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode4_Int8(val) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_Int8

  MODULE FUNCTION MdEncode4_Int16(val) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_Int16

  MODULE FUNCTION MdEncode4_Int32(val) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_Int32

  MODULE FUNCTION MdEncode4_Int64(val) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_Int64

  MODULE FUNCTION MdEncode4_Real32(val) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_Real32

  MODULE FUNCTION MdEncode4_Real64(val) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_Real64

  MODULE FUNCTION MdEncode4_String(val) RESULT(ans)
    TYPE(String), INTENT(IN) :: val(:, :, :)
    !! rank 3 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode4_String
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a rank 4 array to one Markdown table per slice
!
! Returns the text of a rank 4 array `val`.
! The text holds one section for each pair `(k, l)` of indices of the
! third and fourth dimensions.
! Each section starts with the label `( :, :, k, l ) =`.
! A Markdown table of the matrix `val(:, :, k, l)` follows the label.
! A blank line ends each section.
! The index `k` runs fastest.
!
! The array can be an integer, real or `String` array.
! If `val` has no slices, the result is an empty text.
!
! Changes:
!   - 2026-12-11: A blank line ends each section
!   - 2026-12-11: An array with no slices gives an empty text
!
! Examples
!
! - [test 3](|base|MdEncode/examples/MdEncode_test_3.F90)
! - [test 6](|base|MdEncode/examples/MdEncode_test_6.F90)
!   with the full text of two slices
! - [test 10](|base|MdEncode/examples/MdEncode_test_10.F90)
!   with empty arrays
!
! See also: [[MdEncode_Method:MdEncode4_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode5_Int8(val) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_Int8

  MODULE FUNCTION MdEncode5_Int16(val) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_Int16

  MODULE FUNCTION MdEncode5_Int32(val) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_Int32

  MODULE FUNCTION MdEncode5_Int64(val) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_Int64

  MODULE FUNCTION MdEncode5_Real32(val) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_Real32

  MODULE FUNCTION MdEncode5_Real64(val) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_Real64

  MODULE FUNCTION MdEncode5_String(val) RESULT(ans)
    TYPE(String), INTENT(IN) :: val(:, :, :, :)
    !! rank 4 array to convert
    TYPE(String) :: ans
    !! text with one table per slice
  END FUNCTION MdEncode5_String
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a vector to a Markdown table with headers
!
! Returns a Markdown table of the vector `val`.
! The row headers are in `rh` and the column headers are in `ch`.
! The layout depends on `SIZE(ch)` and `SIZE(rh)`.
! Let `n` be `SIZE(val)`.
!
! 1. If `SIZE(ch)` is 1 and `SIZE(rh)` is `n`, the table has two
!    columns.
!    Entry `i` is in row `i`, and `rh(i)` labels that row.
!    `ch(1)` is the header of the value column.
! 2. If `SIZE(ch)` is 1, `SIZE(rh)` is not `n` and `ch(1)` is not
!    blank, the table has one column.
!    `ch(1)` is its header, and the rows have no labels.
! 3. If `SIZE(ch)` is `n` and `n` is larger than 1, the table has one
!    row.
!    `ch` holds the column headers, and `rh(1)` labels the row.
! 4. In all other cases, the table has one row labelled by `rh(1)`.
!    The header row is empty.
!
! In cases 3 and 4, the row label is blank if `rh` is empty.
!
! @note
! The function does not escape special characters.
! See the note of [[MdEncode_Method:MdEncode_String]].
! @endnote
!
! Changes:
!   - 2026-12-11: An empty `rh` gives a blank row label
!   - 2026-12-11: A blank follows each vertical bar in cases 3 and 4
!
! Examples
!
! - [test 4](|base|MdEncode/examples/MdEncode_test_4.F90)
! - [test 7](|base|MdEncode/examples/MdEncode_test_7.F90)
!   with an empty `rh`
! - [test 11](|base|MdEncode/examples/MdEncode_test_11.F90)
!   with the same text as a matrix with one row
!
! See also: [[MdEncode_Method:MdEncode2_Int32]],
! [[MdEncode_Method:MdEncode7_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode6_Int8(val, rh, ch) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_Int8

  MODULE FUNCTION MdEncode6_Int16(val, rh, ch) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_Int16

  MODULE FUNCTION MdEncode6_Int32(val, rh, ch) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_Int32

  MODULE FUNCTION MdEncode6_Int64(val, rh, ch) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_Int64

  MODULE FUNCTION MdEncode6_Real32(val, rh, ch) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_Real32

  MODULE FUNCTION MdEncode6_Real64(val, rh, ch) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_Real64

  MODULE FUNCTION MdEncode6_String(val, rh, ch) RESULT(ans)
    TYPE(String), INTENT(IN) :: val(:)
    !! vector to convert
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode6_String
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Converts a matrix to a Markdown table with headers
!
! Returns a Markdown table of the matrix `val`.
! The row headers are in `rh` and the column headers are in `ch`.
! Let `m` and `n` be the number of rows and columns of `val`.
!
! 1. If `SIZE(ch)` is at least `n` and `SIZE(rh)` is at least `m`,
!    the table has both column and row headers.
! 2. If only `SIZE(ch)` is at least `n`, the table has column headers
!    and no row labels.
! 3. If only `SIZE(rh)` is at least `m`, the table has row labels and
!    an empty header row.
! 4. If both are too short, the table has no headers.
!    The result is the same as `MdEncode(val)`.
!
! Row `i` of `val` is always row `i` of the table.
! This also holds for a matrix with one row or one column.
! The function skips extra entries in `rh` and `ch`.
!
! @note
! The function does not escape special characters.
! See the note of [[MdEncode_Method:MdEncode_String]].
! @endnote
!
! Changes:
!   - 2026-12-11: A matrix with one row or one column keeps its shape
!
! Examples
!
! - [test 5](|base|MdEncode/examples/MdEncode_test_5.F90)
! - [test 8](|base|MdEncode/examples/MdEncode_test_8.F90)
!   with column headers only
! - [test 9](|base|MdEncode/examples/MdEncode_test_9.F90)
!   with one row or one column
!
! See also: [[MdEncode_Method:MdEncode3_Int32]]

INTERFACE MdEncode
  MODULE FUNCTION MdEncode7_Int8(val, rh, ch) RESULT(ans)
    INTEGER(Int8), INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_Int8

  MODULE FUNCTION MdEncode7_Int16(val, rh, ch) RESULT(ans)
    INTEGER(Int16), INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_Int16

  MODULE FUNCTION MdEncode7_Int32(val, rh, ch) RESULT(ans)
    INTEGER(Int32), INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_Int32

  MODULE FUNCTION MdEncode7_Int64(val, rh, ch) RESULT(ans)
    INTEGER(Int64), INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_Int64

  MODULE FUNCTION MdEncode7_Real32(val, rh, ch) RESULT(ans)
    REAL(Real32) , INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_Real32

  MODULE FUNCTION MdEncode7_Real64(val, rh, ch) RESULT(ans)
    REAL(Real64) , INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_Real64

  MODULE FUNCTION MdEncode7_String(val, rh, ch) RESULT(ans)
    TYPE(String) , INTENT(IN) :: val(:, :)
    !! matrix to convert, size `m` by `n`
    TYPE(String), INTENT(IN) :: rh(:)
    !! Row header, entry `i` labels row `i`
    TYPE(String), INTENT(IN) :: ch(:)
    !! Col header, entry `j` heads column `j`
    TYPE(String) :: ans
    !! Markdown table
  END FUNCTION MdEncode7_String

END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                                 StartTabs
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the opening tag of a React tab group
!
! Returns the text `<Tabs>` followed by a line feed.
! Write it before the first tab item of a group.
! Close the group with [[MdEncode_Method:React_EndTabs]].
!
! Examples
!
! - [test 1](|base|MdEncode/examples/React_StartTabs_test_1.F90)
!
! See also: [[MdEncode_Method:React_EndTabs]],
! [[MdEncode_Method:React_StartTabItem]]

INTERFACE
  MODULE FUNCTION React_StartTabs() RESULT(ans)
    TYPE(String) :: ans
    !! the text `<Tabs>` and a line feed
  END FUNCTION React_StartTabs
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 EndTabs
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the closing tag of a React tab group
!
! Returns the text `</Tabs>` followed by a line feed.
! Write it after the last tab item of a group.
!
! Examples
!
! - [test 1](|base|MdEncode/examples/React_StartTabs_test_1.F90)
!
! See also: [[MdEncode_Method:React_StartTabs]],
! [[MdEncode_Method:React_EndTabItem]]

INTERFACE
  MODULE FUNCTION React_EndTabs() RESULT(ans)
    TYPE(String) :: ans
    !! the text `</Tabs>` and a line feed
  END FUNCTION React_EndTabs
END INTERFACE

!----------------------------------------------------------------------------
!                                                             StartTabItem
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the opening tag of one tab in a React tab group
!
! Returns the opening tag of a tab item, followed by a line feed.
! For `VALUE = "1"` and `label = "First"`, the text is
! `<TabItem value="1" label="First" >`.
! The function drops trailing blanks of `VALUE` and `label`.
! Write the content of the tab after this tag.
! Close the tab with [[MdEncode_Method:React_EndTabItem]].
!
! @note
! The function does not check that `VALUE` is unique in the group.
! It also does not escape special characters.
! A double quote in `VALUE` or `label` ends the attribute too early.
! Escape it before the call.
! @endnote
!
! Examples
!
! - [test 1](|base|MdEncode/examples/React_StartTabItem_test_1.F90)
!
! See also: [[MdEncode_Method:React_EndTabItem]],
! [[MdEncode_Method:React_StartTabs]]

INTERFACE
  MODULE FUNCTION React_StartTabItem(VALUE, label) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: VALUE
    !! identifier of the tab; trailing blanks are dropped
    CHARACTER(*), INTENT(IN) :: label
    !! text shown on the tab; trailing blanks are dropped
    TYPE(String) :: ans
    !! the opening tag and a line feed
  END FUNCTION React_StartTabItem
END INTERFACE

!----------------------------------------------------------------------------
!                                                             EndTabItem
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the closing tag of one tab in a React tab group
!
! Returns the text `</TabItem>` followed by a line feed.
! Write it after the content of a tab.
!
! Examples
!
! - [test 1](|base|MdEncode/examples/React_StartTabItem_test_1.F90)
!
! See also: [[MdEncode_Method:React_StartTabItem]],
! [[MdEncode_Method:React_EndTabs]]

INTERFACE
  MODULE FUNCTION React_EndTabItem() RESULT(ans)
    TYPE(String) :: ans
    !! the text `</TabItem>` and a line feed
  END FUNCTION React_EndTabItem
END INTERFACE

END MODULE MdEncode_Method

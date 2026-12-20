! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! https://www.easifem.com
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

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays 4-byte integers
!
! This module gives `DisplayValue` and `ToString` for integers of the kind
! `INT32`. `DisplayValue_Method` collects them with the versions for other
! types.
!
! The modules `DisplayInt8_Method`, `DisplayInt16_Method`,
! `DisplayInt32_Method` and `DisplayInt64_Method` have the same code. Only the
! kind differs. Make each change in all four.
!
! The module started as a copy of a part of DISPMODULE by Kristjan Jonasson.
! DISPMODULE 1.03 is Algorithm 892 in ACM TOMS.
! EASIFEM renamed its procedures.
!
! Copyright (c) 2008, Kristjan Jonasson, Dept. of Computer Science,
! University of Iceland (jonasson@hi.is). This software is free.

MODULE DisplayInt32_Method
USE DisplayBoxUtility, ONLY: BoxSettings_
USE DisplayBoxUtility, ONLY: CopySepToBox
USE DisplayBoxUtility, ONLY: CopyToBox
USE DisplayBoxUtility, ONLY: errormsg
USE DisplayBoxUtility, ONLY: FinishBox
USE DisplayBoxUtility, ONLY: GetBoxSettings
USE DisplayBoxUtility, ONLY: JoinStrings
USE DisplayBoxUtility, ONLY: LastNonBlank
USE DisplayBoxUtility, ONLY: PrepareBox
USE DisplayBoxUtility, ONLY: ReadFormat
USE DisplayBoxUtility, ONLY: ReplaceFormatWidth
USE DisplayBoxUtility, ONLY: ReplaceZeroNaNInf
USE DisplayBoxUtility, ONLY: tosset0
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE

PUBLIC :: DisplayValue
PUBLIC :: ToString

!----------------------------------------------------------------------------
!                                                               DisplayValue
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays 4-byte integers
!
! Displays a scalar, a vector or a matrix, with or without a title.
!
! Examples
!
! - [test 1](|base|Display/examples/DisplayValue_test_1.F90)
!   title and width of the columns
! - [test 4](|base|Display/examples/DisplayValue_test_4.F90)
!   long separator and long string for zeros
! - [test 6](|base|Display/examples/DisplayValue_test_6.F90)
!   width 0, such as `I0`
!
! See also: [[obj_DisplayValue2]], [[obj_DisplayValue4]],
! [[obj_DisplayValue6]]

INTERFACE DisplayValue
  MODULE PROCEDURE &
    obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5, obj_DisplayValue6
END INTERFACE DisplayValue

!----------------------------------------------------------------------------
!                                                                   ToString
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts 4-byte integers to a string
!
! Converts a scalar or a vector to a string, with or without a format.
!
! Examples
!
! - [test 1](|base|Display/examples/ToString_test_1.F90)
!   scalars, vectors and formats
! - [test 4](|base|Display/examples/ToString_test_4.F90)
!   separator
! - [test 6](|base|Display/examples/ToString_test_6.F90)
!   width 0 with a sign or leading zeros
! - [test 7](|base|Display/examples/ToString_test_7.F90)
!   empty vectors
!
! See also: [[obj_ToString2]], [[obj_ToString4]]

INTERFACE ToString
  MODULE PROCEDURE &
    obj_ToString1, obj_ToString2, obj_ToString3, &
    obj_ToString4
END INTERFACE ToString

CONTAINS

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a 4-byte integer scalar
!
! Displays `x` without a title.
! Calls `obj_DisplayValue2` with the style `LEFT`.
!
! See also: [[obj_DisplayValue2]]

SUBROUTINE obj_DisplayValue1(x, fmt, advance, sep, trim, unit, zeroas)
  INTEGER(INT32), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  CALL obj_DisplayValue2('', x, fmt, advance, sep, 'left', trim, &
                         unit, zeroas)
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a 4-byte integer vector
!
! Displays `x` without a title.
! Calls `obj_DisplayValue4` with an empty title.
!
! See also: [[obj_DisplayValue4]]

SUBROUTINE obj_DisplayValue3(x, fmt, advance, lbound, sep, style, trim, &
                             unit, orient, zeroas)
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: LBOUND(:)
  !! lower bounds for the row and column numbers; its presence switches
  !! the numbers on
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style, for example `PAD`, `UNDERLINE` or `NUMBER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `ROW` or `COL`; `ROW` writes the vector as one row
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  CALL obj_DisplayValue4('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, orient, zeroas)
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a 4-byte integer matrix
!
! Displays `x` without a title.
! Calls `obj_DisplayValue6` with an empty title.
!
! See also: [[obj_DisplayValue6]]

SUBROUTINE obj_DisplayValue5(x, fmt, advance, lbound, sep, style, trim, &
                             unit, zeroas)
  INTEGER(INT32), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: LBOUND(:)
  !! lower bounds for the row and column numbers; its presence switches
  !! the numbers on
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style, for example `PAD`, `UNDERLINE` or `NUMBER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  CALL obj_DisplayValue6('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, zeroas)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a 4-byte integer scalar with a title
!
! Displays `x` with the title `title`.
! Writes `x` as a matrix of one entry with `obj_DisplayValue6`.
!
! See also: [[obj_DisplayValue1]], [[obj_DisplayValue6]]

SUBROUTINE obj_DisplayValue2(title, x, fmt, advance, sep, style, trim, &
                             unit, zeroas)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  INTEGER(INT32), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style, for example `PAD`, `UNDERLINE` or `NUMBER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  CALL obj_DisplayValue6(title, RESHAPE([x], [1, 1]), fmt, advance, &
                         sep=sep, style=style, trim=trim, unit=unit, &
                         zeroas=zeroas)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a 4-byte integer vector with a title
!
! Displays `x` with the title `title`.
! With `orient="ROW"` it writes `x` as one row. Otherwise it writes `x` as
! one column.
!
! See also: [[obj_DisplayValue3]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue4(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, orient, zeroas)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: LBOUND(:)
  !! lower bounds for the row and column numbers; its presence switches
  !! the numbers on
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style, for example `PAD`, `UNDERLINE` or `NUMBER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `ROW` or `COL`; `ROW` writes the vector as one row
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  TYPE(BoxSettings_) :: SE

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient, zeroas)

  IF (SE%row) THEN
    CALL obj_DisplayMatrix(title, RESHAPE(x, [1, SIZE(x)]), SE)
  ELSE
    CALL obj_DisplayMatrix(title, RESHAPE(x, [SIZE(x), 1]), SE)
  END IF
END SUBROUTINE obj_DisplayValue4

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue6
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a 4-byte integer matrix with a title
!
! Displays `x` with the title `title`.
! An absent argument takes its value from the settings of
! `SetDisplaySettings`.
!
! See also: [[obj_DisplayValue5]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue6(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, zeroas)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  INTEGER(INT32), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: LBOUND(:)
  !! lower bounds for the row and column numbers; its presence switches
  !! the numbers on
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style, for example `PAD`, `UNDERLINE` or `NUMBER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  TYPE(BoxSettings_) :: SE

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, zeroas=zeroas)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue6

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes a 4-byte integer matrix to a box
!
! Finds the edit descriptor and the widths of the columns with
! `obj_FindEditDesc`. Then fills the box with `obj_FillBox`.
!
! See also: [[obj_FindEditDesc]], [[obj_FillBox]]

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  INTEGER(INT32), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item

  INTEGER(I4B) :: wid(SIZE(x, 2)), nbl(SIZE(x, 2))

  ! This also sets SE%w, which obj_FillBox needs.
  CALL obj_FindEditDesc(x, SE, wid, nbl)
  CALL obj_FillBox(title, x, SE, wid, nbl)
END SUBROUTINE obj_DisplayMatrix

!----------------------------------------------------------------------------
!                                                                obj_FillBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Fills a box with a 4-byte integer matrix
!
! Creates a box, writes `x` to it column by column, and finishes the box.
!
! If `SE%zas` is not empty, it replaces zeros.
!
! See also: [[obj_DisplayMatrix]], [[PrepareBox]], [[FinishBox]]

SUBROUTINE obj_FillBox(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  INTEGER(INT32), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(INOUT) :: wid(:)
  !! widths of the columns, `SIZE(wid) = SIZE(x, 2)`
  INTEGER(I4B), INTENT(INOUT) :: nbl(:)
  !! number of blanks to trim on the left of each column

  CHARACTER(SE%w) :: s(SIZE(x, 1))
  INTEGER(I4B) :: lin1, j, wleft, m, n, widp(SIZE(wid))
  CHARACTER, POINTER :: boxp(:, :)

  m = SIZE(x, 1)
  n = SIZE(x, 2)

  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)

  DO j = 1, n
    IF (m .GT. 0) WRITE (s, SE%ed) x(:, j)

    IF (SE%lzas .GT. 0) THEN
      CALL ReplaceZeroNaNInf(s, SE%zas(1:SE%lzas), x(:, j) .EQ. 0)
    END IF

    CALL CopyToBox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)

    IF (j .LT. n) THEN
      CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
    END IF
  END DO

  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillBox

!----------------------------------------------------------------------------
!                                                           obj_FindEditDesc
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Finds the edit descriptor and the widths of the columns
!
! Sets the edit descriptor `SE%ed` and the field width `SE%w`.
!
! - If the format has a width, they do not change.
! - Without a format, or with the width 0 as in `I0`, the width comes from
!   the largest and the smallest entry. It is at least the width of
!   `SE%zas`.
!
! If `SE%trm` is true, each column gets its own width. Otherwise all
! columns have the width `SE%w`.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a sign or leading zeros,
!     such as `SP,I0` and `I0.3`
!   - 2026-12-16: fixed the alignment with `I0` and a wide `SE%zas`
!
! See also: [[obj_GetEditWidth]], [[obj_GetEntryWidth]]

SUBROUTINE obj_FindEditDesc(x, SE, wid, nbl)
  INTEGER(INT32), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(OUT) :: wid(SIZE(x, 2))
  !! widths of the columns, `SIZE(wid) = SIZE(x, 2)`
  INTEGER(I4B), INTENT(OUT) :: nbl(SIZE(x, 2))
  !! number of blanks to trim on the left of each column

  INTEGER(INT32) :: xmaxv(SIZE(x, 2)), xminv(SIZE(x, 2)), xp, xm
  LOGICAL(LGT) :: xzero(SIZE(x, 2)), xallz(SIZE(x, 2))
  CHARACTER(22) :: s
  INTEGER(I4B) :: ww

  IF (SE%w .EQ. 0) THEN
    ! The format has width 0, as in I0
    ww = obj_GetEntryWidth(MAXVAL(x), MINVAL(x), SE%ed, SE%d)
    ww = MAX(SE%lzas, ww)
    CALL ReplaceFormatWidth(SE%ed, ww)
    SE%w = ww

  ELSE IF (SE%w .LT. 0) THEN
    ! There is no format
    IF (SIZE(x) .EQ. 0) THEN
      SE%ed = '()'
      SE%w = 0
      wid = 0
      RETURN
    END IF

    xp = MAXVAL(x)
    xm = MINVAL(x)
    WRITE (s, '(SS,I0)') xp
    ww = LEN_TRIM(s)
    WRITE (s, '(SS,I0)') xm
    ww = MAX(ww, LEN_TRIM(s))

    ww = MAX(SE%lzas, ww)
    SE%ed = '(SS,Ixx)'
    WRITE (SE%ed(6:7), '(SS,I2)') ww
    SE%w = ww
  END IF

  IF (SE%trm) THEN
    ! largest and smallest entry of each column
    xmaxv = MAXVAL(x, 1)
    xminv = MINVAL(x, 1)

    ! true where a column has some zeros, only zeros
    xzero = ANY(x .EQ. 0_INT32, 1)
    xallz = ALL(x .EQ. 0_INT32, 1)

    CALL obj_GetEditWidth(xmaxv, xminv, xzero, xallz, SE, wid, nbl)
  ELSE
    wid = SE%w
    nbl = 0
  END IF
END SUBROUTINE obj_FindEditDesc

!----------------------------------------------------------------------------
!                                                           obj_GetEditWidth
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the width of each trimmed column
!
! Writes the largest and the smallest entry of each column with `SE%ed`.
! The wider one gives the width of the column.
!
! A column with zeros is at least as wide as `SE%zas`.
!
! See also: [[obj_FindEditDesc]]

SUBROUTINE obj_GetEditWidth(xmaxv, xminv, xzero, xallz, SE, wid, nbl)
  INTEGER(INT32), INTENT(IN) :: xmaxv(:)
  !! largest entry of each column
  INTEGER(INT32), INTENT(IN) :: xminv(:)
  !! smallest entry of each column
  LOGICAL(LGT), INTENT(IN) :: xzero(:)
  !! true for the columns with some zeros
  LOGICAL(LGT), INTENT(IN) :: xallz(:)
  !! true for the columns with only zeros
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(OUT) :: wid(:)
  !! widths of the columns, `SIZE(wid) = SIZE(x, 2)`
  INTEGER(I4B), INTENT(OUT) :: nbl(:)
  !! number of blanks to trim on the left of each column

  CHARACTER(SE%w) :: stmax(SIZE(xmaxv)), stmin(SIZE(xmaxv))
  INTEGER(I4B) :: w

  w = SE%w
  WRITE (stmax, SE%ed) xmaxv
  WRITE (stmin, SE%ed) xminv

  ! number of blanks before the first character
  nbl = MOD(VERIFY(stmin, ' ') + w, w + 1)
  nbl = MIN(nbl, MOD(VERIFY(stmax, ' ') + w, w + 1))
  wid = w - nbl

  IF (SE%lzas .GT. 0) THEN
    wid = MERGE(SE%lzas, wid, xallz)
    wid = MAX(wid, MERGE(SE%lzas, 0, xzero))
    nbl = w - wid
  END IF
END SUBROUTINE obj_GetEditWidth

!----------------------------------------------------------------------------
!                                                              obj_ToString3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a 4-byte integer scalar to a string
!
! Returns `x` as text.
! Uses the format for integers of `SetToStringSettings`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString4]]

FUNCTION obj_ToString3(x) RESULT(st)
  INTEGER(INT32), INTENT(IN) :: x
  !! value to write
  CHARACTER(obj_GetStringLength([x], tosset0%ifmt)) :: st
  !! the text

  st = obj_ToString2([x], tosset0%ifmt)
END FUNCTION obj_ToString3

!----------------------------------------------------------------------------
!                                                              obj_ToString4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a 4-byte integer scalar as a string
!
! Returns `x` as text, written with the format `fmt`.
! An illegal `fmt` gives the text `Illegal format`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString3]], [[obj_ToString2]]

FUNCTION obj_ToString4(x, fmt) RESULT(st)
  INTEGER(INT32), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(obj_GetStringLength([x], fmt)) :: st
  !! the text

  st = obj_ToString2([x], fmt)
END FUNCTION obj_ToString4

!----------------------------------------------------------------------------
!                                                              obj_ToString1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a 4-byte integer vector to a string
!
! Returns the entries of `x` as one text.
! Uses the format for integers of `SetToStringSettings`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString2]]

FUNCTION obj_ToString1(x) RESULT(st)
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(obj_GetStringLength(x, tosset0%ifmt)) :: st
  !! the text

  st = obj_ToString2(x, tosset0%ifmt)
END FUNCTION obj_ToString1

!----------------------------------------------------------------------------
!                                                              obj_ToString2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a 4-byte integer vector as a string
!
! Returns the entries of `x` as one text, written with the format `fmt`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! It trims blanks as `SetToStringSettings` says.
! An illegal `fmt` gives the text `Illegal format`.
!
! Changes:
!   - 2026-12-20: fixed the crash for an empty `x`
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString1]], [[JoinStrings]]

FUNCTION obj_ToString2(x, fmt) RESULT(st)
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  CHARACTER(obj_GetStringLength(x, fmt)) :: st
  !! the text

  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  INTEGER(I4B) :: w, d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    st = errormsg
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    st = ''
    RETURN
  END IF

  WRITE (sa, fmt1) x
  IF ((tosset0%trimb .EQ. 'YES') .OR. (w .EQ. 0)) sa = ADJUSTL(sa)
  CALL JoinStrings(sa, st)
END FUNCTION obj_ToString2

!----------------------------------------------------------------------------
!                                                        obj_GetStringLength
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the length of the text of an integer vector
!
! Returns the length of the text that `obj_ToString2` makes from `x` and
! `fmt`.
!
! Returns:
!   wtot : INTEGER(I4B) - length of the text
!
! See also: [[obj_ToString2]]

PURE FUNCTION obj_GetStringLength(x, fmt) RESULT(wtot)
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  INTEGER(I4B) :: wtot
  !! length of the text

  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  INTEGER(I4B) :: w, d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    wtot = LEN(errormsg)
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    wtot = 0
    RETURN
  END IF

  WRITE (sa, fmt1) x
  IF ((tosset0%trimb .EQ. 'YES') .OR. (w .EQ. 0)) sa = ADJUSTL(sa)
  wtot = SUM(LEN_TRIM(sa)) + (SIZE(x) - 1) * (tosset0%seplen)
END FUNCTION obj_GetStringLength

!----------------------------------------------------------------------------
!                                                  obj_GetMaxWidthFromFormat
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the width of one entry with a format
!
! Returns the width of the format `fmt`.
!
! If the width is 0, as in `I0`, it comes from the entries of `x`.
! An illegal `fmt` gives 1.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a sign or leading zeros,
!     such as `SP,I0` and `I0.3`
!
! Returns:
!   w : INTEGER(I4B) - width of the field
!
! See also: [[obj_GetEntryWidth]], [[obj_GetStringLength]]

PURE FUNCTION obj_GetMaxWidthFromFormat(x, fmt) RESULT(w)
  INTEGER(INT32), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `I5`
  INTEGER(I4B) :: w
  !! width of the field

  INTEGER(I4B) :: d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    ! illegal format
    w = 1
  ELSE IF (w .EQ. 0) THEN
    w = obj_GetEntryWidth(MAXVAL(x), MINVAL(x), fmt1, d)
  END IF
END FUNCTION obj_GetMaxWidthFromFormat

!----------------------------------------------------------------------------
!                                                          obj_GetEntryWidth
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the width that the entries need with a width 0 format
!
! Writes the largest and the smallest entry with `ed`, and returns the
! length of the longer text.
!
! The length includes the plus sign of `SP,I0` and the leading zeros of
! `I0.3`. It is at least 1.
!
! Returns:
!   ans : INTEGER(I4B) - width of the field
!
! See also: [[obj_FindEditDesc]], [[obj_GetMaxWidthFromFormat]]

PURE FUNCTION obj_GetEntryWidth(xmax, xmin, ed, d) RESULT(ans)
  INTEGER(INT32), INTENT(IN) :: xmax
  !! largest entry
  INTEGER(INT32), INTENT(IN) :: xmin
  !! smallest entry
  CHARACTER(*), INTENT(IN) :: ed
  !! format with width 0, for example `(SP,I0)`
  INTEGER(I4B), INTENT(IN) :: d
  !! least number of digits, 3 for `I0.3`; 0 if `ed` has none
  INTEGER(I4B) :: ans
  !! width of the field

  CHARACTER(:), ALLOCATABLE :: s

  ! Binary editing needs the most digits. Add 1 for the sign.
  ALLOCATE (CHARACTER(MAX(INT(BIT_SIZE(xmax), I4B), d) + 1) :: s)

  WRITE (s, ed) xmax
  ans = MAX(1, LEN_TRIM(s))
  WRITE (s, ed) xmin
  ans = MAX(ans, LEN_TRIM(s))
END FUNCTION obj_GetEntryWidth

END MODULE DisplayInt32_Method

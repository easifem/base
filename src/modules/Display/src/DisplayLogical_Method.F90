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
! summary: Displays logical values
!
! This module gives `DisplayValue` and `ToString` for logical values of the
! kind `LGT`. `DisplayValue_Method` collects them with the versions for other
! types.
!
! The module started as a copy of a part of DISPMODULE by Kristjan Jonasson.
! DISPMODULE 1.03 is Algorithm 892 in ACM TOMS.
! EASIFEM renamed its procedures.
!
! Copyright (c) 2008, Kristjan Jonasson, Dept. of Computer Science,
! University of Iceland (jonasson@hi.is). This software is free.

MODULE DisplayLogical_Method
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
USE DisplayBoxUtility, ONLY: tosset0
USE GlobalData, ONLY: I4B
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
! summary: Displays logical values
!
! Displays a scalar, a vector or a matrix, with or without a title.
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
! summary: Converts logical values to a string
!
! Converts a scalar or a vector to a string, with or without a format.
!
! Examples
!
! - [test 2](|base|Display/examples/ToString_test_2.F90)
!   scalars, vectors and formats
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
! summary: Displays a logical scalar
!
! Displays `x` without a title.
! Calls `obj_DisplayValue2` with the style `LEFT`.
!
! See also: [[obj_DisplayValue2]]

SUBROUTINE obj_DisplayValue1(x, fmt, advance, sep, trim, unit)
  LOGICAL(LGT), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output

  CALL obj_DisplayValue2('', x, fmt, advance, sep, 'left', trim, unit)
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a logical vector
!
! Displays `x` without a title.
! Calls `obj_DisplayValue4` with an empty title.
!
! See also: [[obj_DisplayValue4]]

SUBROUTINE obj_DisplayValue3(x, fmt, advance, lbound, sep, style, trim, &
                             unit, orient)
  LOGICAL(LGT), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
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

  CALL obj_DisplayValue4('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, orient)
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a logical matrix
!
! Displays `x` without a title.
! Calls `obj_DisplayValue6` with an empty title.
!
! See also: [[obj_DisplayValue6]]

SUBROUTINE obj_DisplayValue5(x, fmt, advance, lbound, sep, style, trim, unit)
  LOGICAL(LGT), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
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

  CALL obj_DisplayValue6('', x, fmt, advance, lbound, sep, style, trim, unit)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a logical scalar with a title
!
! Displays `x` with the title `title`.
! Writes `x` as a matrix of one entry with `obj_DisplayValue6`.
!
! See also: [[obj_DisplayValue1]], [[obj_DisplayValue6]]

SUBROUTINE obj_DisplayValue2(title, x, fmt, advance, sep, style, trim, unit)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  LOGICAL(LGT), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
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

  CALL obj_DisplayValue6(title, RESHAPE([x], [1, 1]), fmt, advance, &
                         sep=sep, style=style, trim=trim, unit=unit)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a logical vector with a title
!
! Displays `x` with the title `title`.
! With `orient="ROW"` it writes `x` as one row. Otherwise it writes `x` as
! one column.
!
! See also: [[obj_DisplayValue3]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue4(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, orient)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  LOGICAL(LGT), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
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

  TYPE(BoxSettings_) :: SE

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient)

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
! summary: Displays a logical matrix with a title
!
! Displays `x` with the title `title`.
! An absent argument takes its value from the settings of
! `SetDisplaySettings`.
!
! See also: [[obj_DisplayValue5]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue6(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  LOGICAL(LGT), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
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

  TYPE(BoxSettings_) :: SE

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue6

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes a logical matrix to a box
!
! Sets the widths of the columns. Then fills the box with `obj_FillBox`.
!
! Without a format, or if `SE%trm` is true, each entry has one character.
! Otherwise it has the width of the format.
!
! See also: [[obj_FillBox]]

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  LOGICAL(LGT), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item

  INTEGER(I4B) :: wid(SIZE(x, 2)), nbl(SIZE(x, 2))

  IF ((SE%w .LE. 0) .OR. SE%trm) THEN
    ! T and F need one character
    SE%ed = '(L1)'

    IF (SIZE(x) .EQ. 0) THEN
      wid = 0
    ELSE
      wid = 1
    END IF

    SE%w = 1
    nbl = SE%w - wid
  ELSE
    wid = SE%w
    nbl = 0
  END IF

  CALL obj_FillBox(title, x, SE, wid, nbl)
END SUBROUTINE obj_DisplayMatrix

!----------------------------------------------------------------------------
!                                                                obj_FillBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Fills a box with a logical matrix
!
! Creates a box, writes `x` to it column by column, and finishes the box.
!
! See also: [[obj_DisplayMatrix]], [[PrepareBox]], [[FinishBox]]

SUBROUTINE obj_FillBox(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  LOGICAL(LGT), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(INOUT) :: wid(:)
  !! widths of the columns, `SIZE(wid) = SIZE(x, 2)`
  INTEGER(I4B), INTENT(INOUT) :: nbl(:)
  !! number of blanks to trim on the left of each column

  CHARACTER(SE%w) :: s(SIZE(x, 1))
  INTEGER(I4B) :: m, n, lin1, i, j, wleft, widp(SIZE(wid))
  CHARACTER, POINTER :: boxp(:, :)

  m = SIZE(x, 1)
  n = SIZE(x, 2)

  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)

  DO j = 1, n
    IF (m .GT. 0) WRITE (s, SE%ed) (x(i, j), i=1, m)
    CALL CopyToBox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)

    IF (j .LT. n) THEN
      CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
    END IF
  END DO

  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillBox

!----------------------------------------------------------------------------
!                                                              obj_ToString3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a logical scalar to a string
!
! Returns `T` or `F`.
!
! Returns:
!   st : CHARACTER(1) - the text
!
! See also: [[obj_ToString4]]

FUNCTION obj_ToString3(x) RESULT(st)
  LOGICAL(LGT), INTENT(IN) :: x
  !! value to write
  CHARACTER(1) :: st
  !! the text

  st = obj_ToString2([x], 'L1')
END FUNCTION obj_ToString3

!----------------------------------------------------------------------------
!                                                              obj_ToString4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a logical scalar as a string
!
! Returns `x` as text, written with the format `fmt`.
! An illegal `fmt`, or one with width 0, gives the text `Illegal format`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString3]], [[obj_ToString2]]

FUNCTION obj_ToString4(x, fmt) RESULT(st)
  LOGICAL(LGT), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
  CHARACTER(obj_GetStringLength([x], fmt)) :: st
  !! the text

  st = obj_ToString2([x], fmt)
END FUNCTION obj_ToString4

!----------------------------------------------------------------------------
!                                                              obj_ToString1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a logical vector to a string
!
! Returns the entries of `x` as one text. Each entry is `T` or `F`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString2]]

FUNCTION obj_ToString1(x) RESULT(st)
  LOGICAL(LGT), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(1 + (SIZE(x) - 1) * (1 + tosset0%seplen)) :: st
  !! the text

  st = obj_ToString2(x, 'L1')
END FUNCTION obj_ToString1

!----------------------------------------------------------------------------
!                                                              obj_ToString2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a logical vector as a string
!
! Returns the entries of `x` as one text, written with the format `fmt`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! It trims blanks as `SetToStringSettings` says.
! An illegal `fmt`, or one with width 0, gives the text `Illegal format`.
!
! Changes:
!   - 2026-12-20: fixed the crash for an empty `x`
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString1]], [[JoinStrings]]

FUNCTION obj_ToString2(x, fmt) RESULT(st)
  LOGICAL(LGT), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
  CHARACTER(obj_GetStringLength(x, fmt)) :: st
  !! the text

  CHARACTER(obj_GetMaxWidthFromFormat(fmt)) :: sa(SIZE(x))
  INTEGER(I4B) :: w, d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LE. 0) THEN
    st = errormsg
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    st = ''
    RETURN
  END IF

  WRITE (sa, fmt1) x
  IF (tosset0%trimb .EQ. 'YES') sa = ADJUSTL(sa)
  CALL JoinStrings(sa, st)
END FUNCTION obj_ToString2

!----------------------------------------------------------------------------
!                                                        obj_GetStringLength
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the length of the text of a logical vector
!
! Returns the length of the text that `obj_ToString2` makes from `x` and
! `fmt`.
!
! Returns:
!   wtot : INTEGER(I4B) - length of the text
!
! See also: [[obj_ToString2]]

PURE FUNCTION obj_GetStringLength(x, fmt) RESULT(wtot)
  LOGICAL(LGT), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
  INTEGER(I4B) :: wtot
  !! length of the text

  INTEGER(I4B) :: w, d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LE. 0) THEN
    wtot = LEN(errormsg)
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    wtot = 0
    RETURN
  END IF

  IF (tosset0%trimb .EQ. 'YES') wtot = SIZE(x)
  IF (tosset0%trimb .EQ. 'NO') wtot = w * SIZE(x)
  wtot = wtot + (SIZE(x) - 1) * (tosset0%seplen)
END FUNCTION obj_GetStringLength

!----------------------------------------------------------------------------
!                                                  obj_GetMaxWidthFromFormat
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the width of a format
!
! Returns the width of the format `fmt`.
! An illegal `fmt`, or one with width 0, gives 1.
!
! Returns:
!   w : INTEGER(I4B) - width of the field
!
! See also: [[obj_GetStringLength]]

PURE FUNCTION obj_GetMaxWidthFromFormat(fmt) RESULT(w)
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `L3`
  INTEGER(I4B) :: w
  !! width of the field

  INTEGER(I4B) :: d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (w .LE. 0) w = 1
END FUNCTION obj_GetMaxWidthFromFormat

END MODULE DisplayLogical_Method

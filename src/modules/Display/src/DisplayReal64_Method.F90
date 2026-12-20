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
! summary: Displays double precision reals and complex numbers
!
! This module gives `DisplayValue` and `ToString` for reals and complex
! numbers of the kind `REAL64`. `DisplayValue_Method` collects them with the
! versions for other types.
!
! The modules `DisplayReal32_Method`, `DisplayReal64_Method` and
! `DisplayReal128_Method` have the same code. Only the kind differs. Make each
! change in all three.
!
! The module started as a copy of a part of DISPMODULE by Kristjan Jonasson.
! DISPMODULE 1.03 is Algorithm 892 in ACM TOMS.
! EASIFEM renamed its procedures.
!
! Copyright (c) 2008, Kristjan Jonasson, Dept. of Computer Science,
! University of Iceland (jonasson@hi.is). This software is free.

MODULE DisplayReal64_Method
USE DisplayBoxUtility, ONLY: BoxSettings_
USE DisplayBoxUtility, ONLY: CopySepToBox
USE DisplayBoxUtility, ONLY: CopyToBox
USE DisplayBoxUtility, ONLY: DisplayErrorMsg
USE DisplayBoxUtility, ONLY: errormsg
USE DisplayBoxUtility, ONLY: FindRealEditDesc
USE DisplayBoxUtility, ONLY: FinishBox
USE DisplayBoxUtility, ONLY: GetBoxSettings
USE DisplayBoxUtility, ONLY: GetScaleWidth
USE DisplayBoxUtility, ONLY: JoinComplexStrings
USE DisplayBoxUtility, ONLY: JoinStrings
USE DisplayBoxUtility, ONLY: LastNonBlank
USE DisplayBoxUtility, ONLY: PrepareBox
USE DisplayBoxUtility, ONLY: ReadFormat
USE DisplayBoxUtility, ONLY: ReplaceFormatWidth
USE DisplayBoxUtility, ONLY: ReplaceZeroNaNInf
USE DisplayBoxUtility, ONLY: tosset0
USE DisplayBoxUtility, ONLY: TrimReal
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL64
IMPLICIT NONE

PRIVATE

PUBLIC :: DisplayValue
PUBLIC :: ToString

!----------------------------------------------------------------------------
!                                                               DisplayValue
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays double precision reals and complex numbers
!
! Displays a scalar, a vector or a matrix, with or without a title.
!
! The procedures `obj_DisplayValue1` to `obj_DisplayValue6` take reals.
! `obj_DisplayValue7` to `obj_DisplayValue12` take complex numbers.
!
! Examples
!
! - [test 1](|base|Display/examples/DisplayValue_test_1.F90)
!   titles, formats and significant digits
! - [test 5](|base|Display/examples/DisplayValue_test_5.F90)
!   width 0 with a scale factor
!
! See also: [[obj_DisplayValue6]], [[obj_DisplayValue12]]

INTERFACE DisplayValue
  MODULE PROCEDURE &
    obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5, obj_DisplayValue6, &
    obj_DisplayValue7, obj_DisplayValue8, obj_DisplayValue9, &
    obj_DisplayValue10, obj_DisplayValue11, obj_DisplayValue12
END INTERFACE DisplayValue

!----------------------------------------------------------------------------
!                                                                   ToString
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts double precision reals and complex numbers to a string
!
! Converts a scalar or a vector to a string, with or without a format.
!
! The procedures `obj_ToString1` to `obj_ToString4` take reals.
! `obj_ToString5` to `obj_ToString8` take complex numbers.
!
! Examples
!
! - [test 1](|base|Display/examples/ToString_test_1.F90)
!   scalars and vectors
! - [test 3](|base|Display/examples/ToString_test_3.F90)
!   complex numbers with width 0
! - [test 5](|base|Display/examples/ToString_test_5.F90)
!   width 0 with a scale factor
! - [test 7](|base|Display/examples/ToString_test_7.F90)
!   empty vectors
!
! See also: [[obj_ToString2]], [[obj_ToString6]]

INTERFACE ToString
  MODULE PROCEDURE &
    obj_ToString1, obj_ToString2, obj_ToString3, &
    obj_ToString4, obj_ToString5, obj_ToString6, &
    obj_ToString7, obj_ToString8
END INTERFACE ToString

CONTAINS

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision real scalar
!
! Displays `x` without a title.
! Calls `obj_DisplayValue2` with the style `LEFT`.
!
! See also: [[obj_DisplayValue2]]

SUBROUTINE obj_DisplayValue1(x, fmt, advance, digmax, sep, trim, unit, zeroas)
  REAL(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  CALL obj_DisplayValue2('', x, fmt, advance, digmax, sep, 'left', trim, &
                         unit, zeroas)
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision real vector
!
! Displays `x` without a title.
! Calls `obj_DisplayValue4` with an empty title.
!
! See also: [[obj_DisplayValue4]]

SUBROUTINE obj_DisplayValue3(x, fmt, advance, digmax, lbound, sep, style, &
                             trim, unit, orient, zeroas)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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

  CALL obj_DisplayValue4('', x, fmt, advance, digmax, lbound, sep, style, &
                         trim, unit, orient, zeroas)
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision real matrix
!
! Displays `x` without a title.
! Calls `obj_DisplayValue6` with an empty title.
!
! See also: [[obj_DisplayValue6]]

SUBROUTINE obj_DisplayValue5(x, fmt, advance, lbound, sep, style, trim, &
                             unit, digmax, zeroas)
  REAL(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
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
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters

  CALL obj_DisplayValue6('', x, fmt, advance, digmax, lbound, sep, style, &
                         trim, unit, zeroas)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision real scalar with a title
!
! Displays `x` with the title `title`.
! Writes `x` as a matrix of one entry with `obj_DisplayValue6`.
!
! See also: [[obj_DisplayValue1]], [[obj_DisplayValue6]]

SUBROUTINE obj_DisplayValue2(title, x, fmt, advance, digmax, sep, style, &
                             trim, unit, zeroas)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  REAL(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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
                         digmax, sep=sep, style=style, trim=trim, &
                         unit=unit, zeroas=zeroas)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision real vector with a title
!
! Displays `x` with the title `title`.
! With `orient="ROW"` it writes `x` as one row. Otherwise it writes `x` as
! one column.
!
! See also: [[obj_DisplayValue3]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue4(title, x, fmt, advance, digmax, lbound, sep, &
                             style, trim, unit, orient, zeroas)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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
                      trim, unit, orient, zeroas, digmax)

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
! summary: Displays a double precision real matrix with a title
!
! Displays `x` with the title `title`.
! An absent argument takes its value from the settings of
! `SetDisplaySettings`.
!
! See also: [[obj_DisplayValue5]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue6(title, x, fmt, advance, digmax, lbound, sep, &
                             style, trim, unit, zeroas)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  REAL(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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
                      trim, unit, zeroas=zeroas, digmax=digmax)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue6

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes a double precision real matrix to a box
!
! Finds the edit descriptor and the widths of the columns with
! `obj_FindEditDesc`. Then fills the box with `obj_FillBox`.
!
! See also: [[obj_FindEditDesc]], [[obj_FillBox]]

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  REAL(REAL64), INTENT(IN) :: x(:, :)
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
! summary: Fills a box with a double precision real matrix
!
! Creates a box, writes `x` to it column by column, and finishes the box.
!
! If `SE%zas` is not empty, it replaces zeros. NaN, Inf and -Inf become
! `NaN`, `+Inf` and `-Inf`.
!
! See also: [[obj_DisplayMatrix]], [[PrepareBox]], [[FinishBox]]

SUBROUTINE obj_FillBox(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  REAL(REAL64), INTENT(IN) :: x(:, :)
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
  REAL(REAL64) :: xj(SIZE(x, 1)), h

  m = SIZE(x, 1)
  n = SIZE(x, 2)
  h = HUGE(x)

  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)

  DO j = 1, n
    xj = x(:, j)
    IF (m .GT. 0) WRITE (s, SE%ed) xj

    CALL ReplaceZeroNaNInf(s, SE%zas(1:SE%lzas), xj .EQ. 0, xj .NE. xj, &
                           xj .LT. -h, xj .GT. h)
    CALL CopyToBox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)

    IF (j .LT. n) THEN
      CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
    END IF
  END DO

  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillBox

!----------------------------------------------------------------------------
!                                                  obj_GetMaxWidthFromDigits
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the width that the entries need with `d` decimals
!
! Returns a field width that is enough to write each finite entry of `x`
! with the format `F0.d`.
!
! The width is at least 4 if `x` has NaN or Inf.
! It does not include a scale factor. See `GetScaleWidth`.
!
! Returns:
!   w : INTEGER(I4B) - width of the field
!
! See also: [[obj_GetMaxWidthFromFormat]], [[GetScaleWidth]]

PURE FUNCTION obj_GetMaxWidthFromDigits(x, d) RESULT(w)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  INTEGER(I4B), INTENT(IN) :: d
  !! number of decimals
  INTEGER(I4B) :: w
  !! width of the field

  INTEGER(I4B) :: expmax, expmin
  LOGICAL(LGT) :: xfinite(SIZE(x))
  REAL(REAL64) :: xmax, xmin, h
  CHARACTER(12) :: f1, s(2)

  xmin = 0
  xmax = 0
  h = HUGE(h)

  ! true where x is not NaN, Inf or -Inf
  xfinite = (x .EQ. x) .AND. (x .GE. -h) .AND. (x .LE. h)

  IF (.NOT. ANY(xfinite)) THEN
    w = 4
  ELSE
    xmax = MAXVAL(x, mask=xfinite)
    xmin = MINVAL(x, mask=xfinite)
    f1 = '(SS,ES9.0E4)'
    WRITE (s, f1) xmax, xmin
    READ (s(:) (5:9), '(I5)') expmax, expmin
    w = MAX(0, expmax, expmin) + d + 4
  END IF

  IF (.NOT. ALL(xfinite)) w = MAX(w, 4)
END FUNCTION obj_GetMaxWidthFromDigits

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
! - If the format has width 0, as in `F0.3`, the width comes from the
!   entries.
! - Without a format, `FindRealEditDesc` selects `F` or `ES` editing from the
!   largest and the smallest finite entry.
!
! If `SE%trm` is true, each column gets its own width. Otherwise all
! columns have the width `SE%w`.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a scale factor, such as
!     `1PF0.3`
!
! See also: [[obj_GetEditWidth]], [[FindRealEditDesc]]

SUBROUTINE obj_FindEditDesc(x, SE, wid, nbl)
  REAL(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(OUT) :: wid(SIZE(x, 2))
  !! widths of the columns, `SIZE(wid) = SIZE(x, 2)`
  INTEGER(I4B), INTENT(OUT) :: nbl(SIZE(x, 2))
  !! number of blanks to trim on the left of each column

  INTEGER(I4B) :: expmax, expmin, ww, dd, dmx
  REAL(REAL64) :: xmaxv(SIZE(x, 2)), xminv(SIZE(x, 2)), xp, xm, h
  CHARACTER(14) :: f1
  ! could be ES99.89E4; default is ES14.05E4
  CHARACTER(99) :: s
  LOGICAL(LGT) :: xzero(SIZE(x, 2)), xallz(SIZE(x, 2))
  LOGICAL(LGT) :: xfinite(SIZE(x, 1), SIZE(x, 2))
  LOGICAL(LGT) :: xnonn(SIZE(x, 2)), xalln(SIZE(x, 2))

  ! Set f1 here; an initial value would make it SAVE (shared by threads)
  f1 = '(SS,ESxx.xxE4)'
  dmx = SE%dmx
  h = HUGE(h)

  ! true where x is not NaN, Inf or -Inf
  xfinite = (x .EQ. x) .AND. (x .GE. -h) .AND. (x .LE. h)

  IF (SE%w .EQ. 0) THEN
    ! The format has width 0, as in F0.d
    ww = obj_GetMaxWidthFromDigits(RESHAPE(x, [SIZE(x)]), SE%d) + &
         GetScaleWidth(SE%ed)

    IF ((SE%lzas .GT. 0) .AND. ANY(x .EQ. 0.0_REAL64)) THEN
      ww = MAX(ww, SE%lzas)
    END IF

    CALL ReplaceFormatWidth(SE%ed, ww)
    SE%w = ww

  ELSE IF (SE%w .LT. 0) THEN
    ! There is no format
    IF (SIZE(x) .EQ. 0) THEN
      SE%w = 0
      wid = 0
      nbl = 0
      RETURN
    END IF

    IF (ANY(xfinite)) THEN
      xp = MAXVAL(x, mask=xfinite)
      xm = MINVAL(x, mask=xfinite)
      WRITE (f1(7:11), '(SS,I2,".",I2.2)') dmx + 8, dmx - 1
      WRITE (s, f1) xp
      READ (s(dmx + 4:dmx + 8), '(I5)') expmax
      WRITE (s, f1) xm
      READ (s(dmx + 4:dmx + 8), '(I5)') expmin

      CALL FindRealEditDesc(expmax, expmin, dmx, SE%ed, ww, &
                            dd, xm .GE. 0)

      IF (.NOT. ALL(xfinite)) ww = MAX(ww, 4)
      IF ((SE%lzas .GT. 0) .AND. ANY(x .EQ. 0.0_REAL64)) THEN
        ww = MAX(ww, SE%lzas)
      END IF

      IF (SE%ed(5:5) .EQ. 'F') THEN
        ! Stars mean that the entry needs a wider field
        WRITE (s, SE%ed) xp
        IF (s(1:1) .EQ. '*') ww = ww + 1
        WRITE (s, SE%ed) xm
        IF (s(1:1) .EQ. '*') ww = ww + 1
        WRITE (SE%ed(6:10), '(SS,I2,".",I2)') ww, dd
      END IF
    ELSE
      ww = 4
      SE%ed = '(F4.0)'
    END IF

    SE%w = ww
  END IF

  IF (SE%trm) THEN
    ! largest and smallest finite entry of each column
    xmaxv = MAXVAL(x, 1, mask=xfinite)
    xminv = MINVAL(x, 1, mask=xfinite)

    ! true where a column has some zeros, only zeros
    xzero = ANY(x .EQ. 0.0_REAL64, 1)
    xallz = ALL(x .EQ. 0.0_REAL64, 1)

    ! true where a column has some or only Inf, -Inf and NaN
    xnonn = ANY((x .GT. h) .OR. (x .LT. -h) .OR. (x .NE. x), 1)
    xalln = ALL((x .GT. h) .OR. (x .LT. -h) .OR. (x .NE. x), 1)

    CALL obj_GetEditWidth(xmaxv, xminv, xzero, xallz, xnonn, xalln, &
                          SE, wid, nbl)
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
! Writes the largest and the smallest finite entry of each column with
! `SE%ed`. The wider one gives the width of the column.
!
! With `G` editing the width is `SE%w`.
! A column with zeros is at least as wide as `SE%zas`.
! A column with NaN or Inf has at least 4 characters.
!
! See also: [[obj_FindEditDesc]]

SUBROUTINE obj_GetEditWidth(xmaxv, xminv, xzero, xallz, xnonn, xalln, &
                            SE, wid, nbl)
  REAL(REAL64), INTENT(IN) :: xmaxv(:)
  !! largest finite entry of each column
  REAL(REAL64), INTENT(IN) :: xminv(:)
  !! smallest finite entry of each column
  LOGICAL(LGT), INTENT(IN) :: xzero(:)
  !! true for the columns with some zeros
  LOGICAL(LGT), INTENT(IN) :: xallz(:)
  !! true for the columns with only zeros
  LOGICAL(LGT), INTENT(IN) :: xnonn(:)
  !! true for the columns with some NaN or Inf
  LOGICAL(LGT), INTENT(IN) :: xalln(:)
  !! true for the columns with only NaN or Inf
  TYPE(BoxSettings_), INTENT(IN) :: SE
  !! settings of the item
  INTEGER(I4B), INTENT(OUT) :: wid(:)
  !! widths of the columns, `SIZE(wid) = SIZE(x, 2)`
  INTEGER(I4B), INTENT(OUT) :: nbl(:)
  !! number of blanks to trim on the left of each column

  CHARACTER(SE%w) :: stmax(SIZE(xmaxv)), stmin(SIZE(xmaxv))
  INTEGER(I4B) :: w

  w = SE%w
  WRITE (stmin, SE%ed) xminv
  WRITE (stmax, SE%ed) xmaxv

  ! number of blanks before the first character
  nbl = MOD(VERIFY(stmin, ' ') + w, w + 1)
  nbl = MIN(nbl, MOD(VERIFY(stmax, ' ') + w, w + 1))

  IF (SE%gedit) THEN
    wid = w
  ELSE
    wid = LEN_TRIM(ADJUSTL(stmin))
    wid = MAX(wid, LEN_TRIM(ADJUSTL(stmax)))
  END IF

  IF (SE%lzas .GT. 0) THEN
    wid = MERGE(SE%lzas, wid, xallz)
    wid = MAX(wid, MERGE(SE%lzas, 0, xzero))
  END IF

  wid = MERGE(4, wid, xalln)
  wid = MAX(wid, MERGE(4, 0, xnonn))
  nbl = w - wid
END SUBROUTINE obj_GetEditWidth

!----------------------------------------------------------------------------
!                                                              obj_ToString3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a double precision real scalar to a string
!
! Returns `x` as text.
! Uses the format for reals of `SetToStringSettings`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString4]]

FUNCTION obj_ToString3(x) RESULT(st)
  REAL(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(obj_GetStringLength([x], tosset0%rfmt)) :: st
  !! the text

  st = obj_ToString2([x], tosset0%rfmt)
END FUNCTION obj_ToString3

!----------------------------------------------------------------------------
!                                                              obj_ToString4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a double precision real scalar as a string
!
! Returns `x` as text, written with the format `fmt`.
! An illegal `fmt` gives the text `Illegal format`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString3]], [[obj_ToString2]]

FUNCTION obj_ToString4(x, fmt) RESULT(st)
  REAL(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(obj_GetStringLength([x], fmt)) :: st
  !! the text

  st = obj_ToString2([x], fmt)
END FUNCTION obj_ToString4

!----------------------------------------------------------------------------
!                                                              obj_ToString1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a double precision real vector to a string
!
! Returns the entries of `x` as one text.
! Uses the format for reals of `SetToStringSettings`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString2]]

FUNCTION obj_ToString1(x) RESULT(st)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(obj_GetStringLength(x, tosset0%rfmt)) :: st
  !! the text

  st = obj_ToString2(x, tosset0%rfmt)
END FUNCTION obj_ToString1

!----------------------------------------------------------------------------
!                                                              obj_ToString2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a double precision real vector as a string
!
! Returns the entries of `x` as one text, written with the format `fmt`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! It trims blanks and zeros as `SetToStringSettings` says.
! An illegal `fmt` gives the text `Illegal format`.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a scale factor, such as
!     `1PF0.3`
!   - 2026-12-20: fixed the crash for an empty `x`
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString1]], [[TrimReal]], [[JoinStrings]]

FUNCTION obj_ToString2(x, fmt) RESULT(st)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(obj_GetStringLength(x, fmt)) :: st
  !! the text

  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  ! 5 for ReadFormat and 3 for ReplaceFormatWidth
  INTEGER(I4B) :: w, d, ww
  LOGICAL(LGT) :: gedit

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    st = errormsg
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    st = ''
    RETURN
  END IF

  IF (w .EQ. 0) THEN
    ww = obj_GetMaxWidthFromDigits(x, d) + GetScaleWidth(fmt1)
    CALL ReplaceFormatWidth(fmt1, ww)
  END IF

  WRITE (sa, fmt1) x
  CALL TrimReal(sa, gedit, w)
  CALL JoinStrings(sa, st)
END FUNCTION obj_ToString2

!----------------------------------------------------------------------------
!                                                        obj_GetStringLength
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the length of the text of a real vector
!
! Returns the length of the text that `obj_ToString2` makes from `x` and
! `fmt`.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a scale factor, such as
!     `1PF0.3`
!
! Returns:
!   wtot : INTEGER(I4B) - length of the text
!
! See also: [[obj_ToString2]]

PURE FUNCTION obj_GetStringLength(x, fmt) RESULT(wtot)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  INTEGER(I4B) :: wtot
  !! length of the text

  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  INTEGER(I4B) :: w, d, ww
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  ! 5 for ReadFormat and 3 for ReplaceFormatWidth

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    wtot = LEN(errormsg)
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    wtot = 0
    RETURN
  END IF

  IF (w .EQ. 0) THEN
    ww = obj_GetMaxWidthFromDigits(x, d) + GetScaleWidth(fmt1)
    CALL ReplaceFormatWidth(fmt1, ww)
  END IF

  WRITE (sa, fmt1) x
  CALL TrimReal(sa, gedit, w)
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
! If the width is 0, as in `F0.3`, it comes from the entries of `x`.
! An illegal `fmt` gives 1.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a scale factor, such as
!     `1PF0.3`
!
! Returns:
!   w : INTEGER(I4B) - width of the field
!
! See also: [[obj_GetMaxWidthFromDigits]], [[GetScaleWidth]]

PURE FUNCTION obj_GetMaxWidthFromFormat(x, fmt) RESULT(w)
  REAL(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  INTEGER(I4B) :: w
  !! width of the field

  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  INTEGER(I4B) :: d
  LOGICAL(LGT) :: gedit

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    ! illegal format
    w = 1
  ELSE IF (w .EQ. 0) THEN
    w = obj_GetMaxWidthFromDigits(x, d) + GetScaleWidth(fmt1)
  END IF
END FUNCTION obj_GetMaxWidthFromFormat

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue7
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision complex scalar
!
! Displays `x` without a title.
! Calls `obj_DisplayValue8` with the style `LEFT`.
!
! See also: [[obj_DisplayValue8]]

SUBROUTINE obj_DisplayValue7(x, fmt, fmt_imag, advance, digmax, sep, trim, &
                             unit)
  COMPLEX(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the real parts, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt_imag
  !! format of the imaginary parts; it needs `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output

  CALL obj_DisplayValue8('', x, fmt, fmt_imag, advance, digmax, sep, &
                         'left', trim, unit)
END SUBROUTINE obj_DisplayValue7

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue9
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision complex vector
!
! Displays `x` without a title.
! Calls `obj_DisplayValue10` with an empty title.
!
! See also: [[obj_DisplayValue10]]

SUBROUTINE obj_DisplayValue9(x, fmt, fmt_imag, advance, digmax, lbound, sep, &
                             style, trim, unit, orient)
  COMPLEX(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the real parts, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt_imag
  !! format of the imaginary parts; it needs `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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

  CALL obj_DisplayValue10('', x, fmt, fmt_imag, advance, digmax, lbound, &
                          sep, style, trim, unit, orient)
END SUBROUTINE obj_DisplayValue9

!----------------------------------------------------------------------------
!                                                         obj_DisplayValue11
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision complex matrix
!
! Displays `x` without a title.
! Calls `obj_DisplayValue12` with an empty title.
!
! See also: [[obj_DisplayValue12]]

SUBROUTINE obj_DisplayValue11(x, fmt, fmt_imag, advance, digmax, lbound, &
                              sep, style, trim, unit)
  COMPLEX(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the real parts, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt_imag
  !! format of the imaginary parts; it needs `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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

  CALL obj_DisplayValue12('', x, fmt, fmt_imag, advance, digmax, lbound, &
                          sep, style, trim, unit)
END SUBROUTINE obj_DisplayValue11

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue8
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision complex scalar with a title
!
! Displays `x` with the title `title`.
! Writes `x` as a matrix of one entry with `obj_DisplayValue12`.
!
! Without `fmt_imag`, the imaginary parts have the format of the real parts.
! If `fmt_imag` is present without `fmt`, it writes an error message and
! nothing else.
!
! See also: [[obj_DisplayValue7]], [[obj_DisplayValue12]]

SUBROUTINE obj_DisplayValue8(title, x, fmt, fmt_imag, advance, digmax, sep, &
                             style, trim, unit)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  COMPLEX(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the real parts, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt_imag
  !! format of the imaginary parts; it needs `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style, for example `PAD`, `UNDERLINE` or `NUMBER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trim
  !! `YES`, `NO` or `AUTO`; `AUTO` trims the columns if `fmt` is absent
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output

  CALL obj_DisplayValue12(title, RESHAPE([x], [1, 1]), fmt, fmt_imag, &
                          advance, digmax, sep=sep, style=style, &
                          trim=trim, unit=unit)
END SUBROUTINE obj_DisplayValue8

!----------------------------------------------------------------------------
!                                                         obj_DisplayValue10
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision complex vector with a title
!
! Displays `x` with the title `title`.
! With `orient="ROW"` it writes `x` as one row. Otherwise it writes `x` as
! one column.
!
! Without `fmt_imag`, the imaginary parts have the format of the real parts.
! If `fmt_imag` is present without `fmt`, it writes an error message and
! nothing else.
!
! See also: [[obj_DisplayValue9]], [[obj_DisplayComplexMatrix]]

SUBROUTINE obj_DisplayValue10(title, x, fmt, fmt_imag, advance, digmax, &
                              lbound, sep, style, trim, unit, orient)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  COMPLEX(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the real parts, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt_imag
  !! format of the imaginary parts; it needs `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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

  TYPE(BoxSettings_) :: SE, SEim

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient, digmax=digmax)

  IF (PRESENT(fmt_imag)) THEN
    IF (.NOT. PRESENT(fmt)) THEN
      CALL DisplayErrorMsg('DisplayValue: error, FMT must be present '// &
                           'if FMT_IMAG is present')
      RETURN
    END IF

    CALL GetBoxSettings(SEim, title, SHAPE(x), fmt_imag)
  ELSE
    SEim = SE
  END IF

  IF (SE%row) THEN
    CALL obj_DisplayComplexMatrix(title, RESHAPE(x, [1, SIZE(x)]), SE, &
                                  SEim, n=SIZE(x))
  ELSE
    CALL obj_DisplayComplexMatrix(title, RESHAPE(x, [SIZE(x), 1]), SE, &
                                  SEim, n=1)
  END IF
END SUBROUTINE obj_DisplayValue10

!----------------------------------------------------------------------------
!                                                         obj_DisplayValue12
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a double precision complex matrix with a title
!
! Displays `x` with the title `title`.
! An absent argument takes its value from the settings of
! `SetDisplaySettings`.
!
! Without `fmt_imag`, the imaginary parts have the format of the real parts.
! If `fmt_imag` is present without `fmt`, it writes an error message and
! nothing else.
!
! See also: [[obj_DisplayValue11]], [[obj_DisplayComplexMatrix]]

SUBROUTINE obj_DisplayValue12(title, x, fmt, fmt_imag, advance, digmax, &
                              lbound, sep, style, trim, unit)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  COMPLEX(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the real parts, for example `F5.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt_imag
  !! format of the imaginary parts; it needs `fmt`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`; with `NO` the next item goes to the right
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89; not used with `fmt`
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

  TYPE(BoxSettings_) :: SE, SEim

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, digmax=digmax)

  IF (PRESENT(fmt_imag)) THEN
    IF (.NOT. PRESENT(fmt)) THEN
      CALL DisplayErrorMsg('DisplayValue: error, FMT must be present '// &
                           'if FMT_IMAG is present')
      RETURN
    END IF

    CALL GetBoxSettings(SEim, title, SHAPE(x), fmt_imag)
  ELSE
    SEim = SE
  END IF

  CALL obj_DisplayComplexMatrix(title, x, SE, SEim, n=SIZE(x, 2))
END SUBROUTINE obj_DisplayValue12

!----------------------------------------------------------------------------
!                                                   obj_DisplayComplexMatrix
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes a double precision complex matrix to a box
!
! Finds the edit descriptor and the widths of the real parts with `SE`, and
! of the imaginary parts with `SEim`. Then fills the box with
! `obj_FillComplexBox`.
!
! See also: [[obj_FindEditDesc]], [[obj_FillComplexBox]]

SUBROUTINE obj_DisplayComplexMatrix(title, x, SE, SEim, n)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  COMPLEX(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item and of the real parts
  TYPE(BoxSettings_), INTENT(INOUT) :: SEim
  !! settings of the imaginary parts
  INTEGER(I4B), INTENT(IN) :: n
  !! number of columns of `x`

  INTEGER(I4B) :: widre(n), widim(n), nblre(n), nblim(n)

  ! These also set SE%w and SEim%w, which obj_FillComplexBox needs.
  CALL obj_FindEditDesc(REAL(x), SE, widre, nblre)
  CALL obj_FindEditDesc(ABS(AIMAG(x)), SEim, widim, nblim)

  CALL obj_FillComplexBox(title, x, SE, SEim, widre, widim, nblre, nblim, &
                          m=SIZE(x, 1), n=SIZE(x, 2))
END SUBROUTINE obj_DisplayComplexMatrix

!----------------------------------------------------------------------------
!                                                         obj_FillComplexBox
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Fills a box with a double precision complex matrix
!
! Creates a box, writes `x` to it column by column, and finishes the box.
! An entry looks like `1.5 + 2.0i` or `1.5 - 2.0i`.
!
! Zeros stay numbers. The setting `zeroas` does not replace them.
!
! See also: [[obj_DisplayComplexMatrix]], [[PrepareBox]], [[FinishBox]]

SUBROUTINE obj_FillComplexBox(title, x, SE, SEim, widre, widim, nblre, &
                              nblim, m, n)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  COMPLEX(REAL64), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item and of the real parts
  TYPE(BoxSettings_), INTENT(INOUT) :: SEim
  !! settings of the imaginary parts
  INTEGER(I4B), INTENT(IN) :: widre(:)
  !! widths of the real parts, one for each column
  INTEGER(I4B), INTENT(IN) :: widim(:)
  !! widths of the imaginary parts, one for each column
  INTEGER(I4B), INTENT(IN) :: nblre(:)
  !! number of blanks to trim on the left of the real parts
  INTEGER(I4B), INTENT(IN) :: nblim(:)
  !! number of blanks to trim on the left of the imaginary parts
  INTEGER(I4B), INTENT(IN) :: m
  !! number of rows of `x`
  INTEGER(I4B), INTENT(IN) :: n
  !! number of columns of `x`

  CHARACTER(SE%w) :: s(m)
  CHARACTER(SEim%w) :: sim(m)
  CHARACTER(3) :: sgn(m)
  INTEGER(I4B) :: lin1, i, j, wleft, wid(n), widp(n)
  CHARACTER, POINTER :: boxp(:, :)

  SE%zas = ''
  SEim%zas = ''

  ! 4 for the sign with its blanks and the i
  wid = widre + widim + 4
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)

  DO j = 1, n
    IF (m .GT. 0) WRITE (s, SE%ed) (REAL(x(i, j)), i=1, m)
    CALL CopyToBox(s, lin1, widre(j), widp(j) - widim(j) - 4, &
                   nblre(j), boxp, wleft)

    DO i = 1, m
      IF (AIMAG(x(i, j)) .LT. 0) THEN
        sgn(i) = ' - '
      ELSE
        sgn(i) = ' + '
      END IF
    END DO
    CALL CopyToBox(sgn, lin1, 3, 3, 0, boxp, wleft)

    IF (m .GT. 0) WRITE (sim, SEim%ed) (ABS(AIMAG(x(i, j))), i=1, m)
    CALL CopyToBox(sim, lin1, widim(j), widim(j), nblim(j), &
                   boxp, wleft)
    CALL CopySepToBox('i', m, lin1, boxp, wleft)

    IF (j .LT. n) THEN
      CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
    END IF
  END DO

  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillComplexBox

!----------------------------------------------------------------------------
!                                                              obj_ToString7
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a double precision complex scalar to a string
!
! Returns `x` as text.
! Uses the format for reals of `SetToStringSettings`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString8]]

FUNCTION obj_ToString7(x) RESULT(st)
  COMPLEX(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(obj_GetComplexScalarLength(x, tosset0%rfmt)) :: st
  !! the text

  st = obj_ToString6([x], tosset0%rfmt)
END FUNCTION obj_ToString7

!----------------------------------------------------------------------------
!                                                              obj_ToString8
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a double precision complex scalar as a string
!
! Returns `x` as text, written with the format `fmt`.
! An illegal `fmt` gives the text `Illegal format`.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString7]], [[obj_ToString6]]

FUNCTION obj_ToString8(x, fmt) RESULT(st)
  COMPLEX(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(obj_GetComplexScalarLength(x, fmt)) :: st
  !! the text

  st = obj_ToString6([x], fmt)
END FUNCTION obj_ToString8

!----------------------------------------------------------------------------
!                                                              obj_ToString5
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Converts a double precision complex vector to a string
!
! Returns the entries of `x` as one text.
! Uses the format for reals of `SetToStringSettings`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString6]]

FUNCTION obj_ToString5(x) RESULT(st)
  COMPLEX(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(obj_GetComplexStringLength(x, tosset0%rfmt)) :: st
  !! the text

  st = obj_ToString6(x, tosset0%rfmt)
END FUNCTION obj_ToString5

!----------------------------------------------------------------------------
!                                                              obj_ToString6
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Formats a double precision complex vector as a string
!
! Returns the entries of `x` as one text, written with the format `fmt`.
! An entry looks like `1.5 + 2.0i` or `1.5 - 2.0i`.
! The separator of `SetToStringSettings` goes between the entries.
! An empty `x` gives an empty text.
!
! It trims blanks and zeros as `SetToStringSettings` says.
! An illegal `fmt` gives the text `Illegal format`.
!
! Changes:
!   - 2026-12-16: fixed formats with width 0 and a scale factor, such as
!     `1PF0.3`
!   - 2026-12-20: fixed the crash for an empty `x`
!
! Returns:
!   st : CHARACTER(*) - the text
!
! See also: [[obj_ToString5]], [[TrimReal]], [[JoinComplexStrings]]

FUNCTION obj_ToString6(x, fmt) RESULT(st)
  COMPLEX(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  CHARACTER(obj_GetComplexStringLength(x, fmt)) :: st
  !! the text

  ! sar and sai share one length because fmt1 uses one width for both.
  ! x-real(x) instead of aimag(x) to enable the function
  CHARACTER(MAX(obj_GetMaxWidthFromFormat(REAL(x), fmt), &
                obj_GetMaxWidthFromFormat(ABS(x - REAL(x)), fmt))) :: &
    sar(SIZE(x)), sai(SIZE(x))
  CHARACTER(1) :: sgn(SIZE(x))
  ! to pass -stand:f95 switch of the ifort compiler.
  INTEGER(I4B) :: w, d, wr, wi, i
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  ! 5 for ReadFormat and 3 for ReplaceFormatWidth
  REAL(REAL64) :: xre(SIZE(x)), xim(SIZE(x)), h

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  xre = REAL(x)
  xim = AIMAG(x)
  h = HUGE(h)

  IF (w .LT. 0) THEN
    st = errormsg
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    st = ''
    RETURN
  END IF

  IF (w .EQ. 0) THEN
    wr = obj_GetMaxWidthFromDigits(xre, d) + GetScaleWidth(fmt1)
    wi = obj_GetMaxWidthFromDigits(ABS(xim), d) + GetScaleWidth(fmt1)
    CALL ReplaceFormatWidth(fmt1, MAX(wr, wi))
  END IF

  WRITE (sar, fmt1) REAL(x)
  WRITE (sai, fmt1) ABS(AIMAG(x))
  CALL TrimReal(sar, gedit, w)
  CALL TrimReal(sai, gedit, w)

  DO i = 1, SIZE(x)
    IF (AIMAG(x(i)) .LT. 0) THEN
      sgn(i) = '-'
    ELSE
      sgn(i) = '+'
    END IF
  END DO

  CALL JoinComplexStrings(sar, sgn, sai, st)
END FUNCTION obj_ToString6

!----------------------------------------------------------------------------
!                                                 obj_GetComplexScalarLength
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the length of the text of a complex scalar
!
! Returns the length of the text that `obj_ToString8` makes from `x` and
! `fmt`.
!
! Returns:
!   wtot : INTEGER(I4B) - length of the text
!
! See also: [[obj_ToString8]]

PURE FUNCTION obj_GetComplexScalarLength(x, fmt) RESULT(wtot)
  COMPLEX(REAL64), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  INTEGER(I4B) :: wtot
  !! length of the text

  INTEGER(I4B) :: w, d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    wtot = LEN(errormsg)
    RETURN
  END IF

  wtot = obj_GetStringLength([REAL(x)], fmt) + &
         obj_GetStringLength([ABS(AIMAG(x))], fmt) + 4
END FUNCTION obj_GetComplexScalarLength

!----------------------------------------------------------------------------
!                                                 obj_GetComplexStringLength
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the length of the text of a complex vector
!
! Returns the length of the text that `obj_ToString6` makes from `x` and
! `fmt`.
!
! Returns:
!   wtot : INTEGER(I4B) - length of the text
!
! See also: [[obj_ToString6]]

PURE FUNCTION obj_GetComplexStringLength(x, fmt) RESULT(wtot)
  COMPLEX(REAL64), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the entries, for example `F5.2`
  INTEGER(I4B) :: wtot
  !! length of the text

  INTEGER(I4B) :: w, d
  LOGICAL(LGT) :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1

  CALL ReadFormat(fmt, fmt1, w, d, gedit)

  IF (w .LT. 0) THEN
    wtot = LEN(errormsg)
    RETURN
  END IF

  IF (SIZE(x) .EQ. 0) THEN
    wtot = 0
    RETURN
  END IF

  wtot = obj_GetStringLength(REAL(x), fmt) + &
         obj_GetStringLength(ABS(AIMAG(x)), fmt) + &
         SIZE(x) * 4 - (SIZE(x) - 1) * (tosset0%seplen)
  ! subtract seplen because it has been added twice in obj_GetStringLength
END FUNCTION obj_GetComplexStringLength

END MODULE DisplayReal64_Method

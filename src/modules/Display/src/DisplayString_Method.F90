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
! summary: Displays strings
!
! This module gives `DisplayValue` for strings. `DisplayValue_Method` collects
! it with the versions for other types.
!
! The module started as a copy of a part of DISPMODULE by Kristjan Jonasson.
! DISPMODULE 1.03 is Algorithm 892 in ACM TOMS.
! EASIFEM renamed its procedures.
!
! Copyright (c) 2008, Kristjan Jonasson, Dept. of Computer Science,
! University of Iceland (jonasson@hi.is). This software is free.

MODULE DisplayString_Method
USE DisplayBoxUtility, ONLY: BoxSettings_
USE DisplayBoxUtility, ONLY: CopySepToBox
USE DisplayBoxUtility, ONLY: CopyToBox
USE DisplayBoxUtility, ONLY: FinishBox
USE DisplayBoxUtility, ONLY: GetBoxSettings
USE DisplayBoxUtility, ONLY: PrepareBox
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE

PUBLIC :: DisplayValue

!----------------------------------------------------------------------------
!                                                               DisplayValue
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays strings
!
! Displays a scalar, a vector or a matrix, with or without a title.
!
! Examples
!
! - [test 1](|base|Display/examples/DisplayValue_test_1.F90)
!   the title alone
! - [test 2](|base|Display/examples/DisplayValue_test_2.F90)
!   trimming of common blanks
! - [test 3](|base|Display/examples/DisplayValue_test_3.F90)
!   formats shorter and longer than the string
! - [test 7](|base|Display/examples/DisplayValue_test_7.F90)
!   blank strings, and trimming with a format
!
! See also: [[obj_DisplayValue1]], [[obj_DisplayValue3]],
! [[obj_DisplayValue5]]

INTERFACE DisplayValue
  MODULE PROCEDURE &
    obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5
END INTERFACE DisplayValue

CONTAINS

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a string vector
!
! Displays `x` without a title.
! Calls `obj_DisplayValue3` with an empty title.
!
! See also: [[obj_DisplayValue3]]

SUBROUTINE obj_DisplayValue2(x, fmt, advance, lbound, sep, style, trim, &
                             unit, orient)
  CHARACTER(*), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `A10`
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

  CALL obj_DisplayValue3('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, orient)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a string matrix
!
! Displays `x` without a title.
! Calls `obj_DisplayValue5` with an empty title.
!
! See also: [[obj_DisplayValue5]]

SUBROUTINE obj_DisplayValue4(x, fmt, advance, lbound, sep, style, trim, unit)
  CHARACTER(*), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `A10`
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

  CALL obj_DisplayValue5('', x, fmt, advance, lbound, sep, style, trim, unit)
END SUBROUTINE obj_DisplayValue4

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a string with or without a title
!
! Displays `x` with the title `title`.
!
! With only one of `title` and `x`, it displays that string without a title.
! Without both, it displays an empty item.
!
! See also: [[obj_DisplayScalarString]]

SUBROUTINE obj_DisplayValue1(title, x, fmt, advance, sep, style, trim, unit)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: title
  !! title of the item
  CHARACTER(*), OPTIONAL, INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `A10`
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

  CHARACTER(0) :: empty(1, 0)

  empty = ''

  IF (PRESENT(title) .AND. PRESENT(x)) THEN
    CALL obj_DisplayScalarString(title, x, fmt, advance, sep=sep, &
                                 style=style, trim=trim, unit=unit)
  ELSE IF (PRESENT(x)) THEN
    CALL obj_DisplayScalarString('', x, fmt, advance, sep=sep, &
                                 style='left', trim=trim, unit=unit)
  ELSE IF (PRESENT(title)) THEN
    CALL obj_DisplayScalarString('', title, fmt, advance, sep=sep, &
                                 style='left', trim=trim, unit=unit)
  ELSE
    CALL obj_DisplayValue5('', empty, fmt, advance, sep=sep, style=style, &
                           trim=trim, unit=unit)
  END IF
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                    obj_DisplayScalarString
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a string as a matrix of one entry
!
! Displays `x` with the title `title`.
! Copies `x` to a matrix of one entry and calls `obj_DisplayValue5`.
!
! @note
! The copy avoids a bug of gfortran with `RESHAPE` of a scalar string.
! @endnote
!
! See also: [[obj_DisplayValue1]], [[obj_DisplayValue5]]

SUBROUTINE obj_DisplayScalarString(title, x, fmt, advance, sep, style, &
                                   trim, unit)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  CHARACTER(*), INTENT(IN) :: x
  !! value to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `A10`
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

  CHARACTER(LEN(x)) :: xm(1, 1)

  xm(1, 1) = x
  CALL obj_DisplayValue5(title, xm, fmt, advance, sep=sep, style=style, &
                         trim=trim, unit=unit)
END SUBROUTINE obj_DisplayScalarString

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a string vector with a title
!
! Displays `x` with the title `title`.
! With `orient="ROW"` it writes `x` as one row. Otherwise it writes `x` as
! one column.
!
! See also: [[obj_DisplayValue2]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue3(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, orient)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  CHARACTER(*), INTENT(IN) :: x(:)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `A10`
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
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Displays a string matrix with a title
!
! Displays `x` with the title `title`.
! An absent argument takes its value from the settings of
! `SetDisplaySettings`.
!
! See also: [[obj_DisplayValue4]], [[obj_DisplayMatrix]]

SUBROUTINE obj_DisplayValue5(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  CHARACTER(*), INTENT(IN) :: x(:, :)
  !! entries to write
  CHARACTER(*), OPTIONAL, INTENT(IN) :: fmt
  !! format of the entries, for example `A10`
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
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes a string matrix to a box
!
! Creates a box, writes `x` to it column by column, and finishes the box.
!
! If `SE%trm` is true, it drops the blanks that all entries of a column have
! in common. It does so on both sides. A blank column gets the width 0.
!
! Otherwise each column has the width of the format. A long format adds
! blanks on the left.
!
! In both cases a short format keeps the first characters, as `A` editing
! does.
!
! Changes:
!   - 2026-12-16: fixed columns with blank strings only
!   - 2026-12-16: a short format now has an effect with trimming too
!
! See also: [[PrepareBox]], [[CopyToBox]], [[FinishBox]]

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(IN) :: title
  !! title of the item
  CHARACTER(*), INTENT(IN) :: x(:, :)
  !! entries to write
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  !! settings of the item

  CHARACTER, POINTER :: boxp(:, :)
  INTEGER(I4B) :: m, n, j, lin1, wleft, lx, w, lc
  INTEGER(I4B) :: wid(SIZE(x, 2)), nbl(SIZE(x, 2)), widp(SIZE(x, 2))
  INTEGER(I4B) :: n1(SIZE(x, 2)), n2(SIZE(x, 2))

  m = SIZE(x, 1)
  n = SIZE(x, 2)
  lx = LEN(x)
  w = SE%w
  IF (w .LE. 0) w = lx

  ! A short fmt (w < lx) keeps the leftmost w characters, as Fortran A
  ! editing does. lc is the number of these characters.
  lc = MIN(lx, w)

  IF (SE%trm .AND. (SIZE(x) .GT. 0)) THEN
    ! First and last character to copy. VERIFY gives 0 for a blank entry,
    ! and the MOD expression replaces this 0 by lc + 1.
    n1 = MINVAL(MOD(VERIFY(x(:, :) (1:lc), ' ') - lc - 1, lc + 1), 1) + lc + 1
    n2 = MAXVAL(VERIFY(x(:, :) (1:lc), ' ', back=.TRUE.), 1)

    ! A blank column has the width 0
    WHERE (n2 .EQ. 0) n1 = 1
    wid = n2 - n1 + 1
    nbl = w - wid
  ELSE
    n1 = 1
    n2 = w
    wid = w
    nbl = 0
  END IF

  IF (ALL(wid .EQ. 0)) n = 0
  SE%w = w
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)

  DO j = 1, n
    IF (SE%trm) THEN
      ! The substring n1:n2 already drops the common blanks,
      ! so no more characters are skipped (nblj = 0).
      CALL CopyToBox(x(:, j) (n1(j):n2(j)), lin1, wid(j), widp(j), &
                     0, boxp, wleft)
    ELSE
      IF (widp(j) .GT. lc) THEN
        CALL CopySepToBox(REPEAT(' ', widp(j) - lc), m, lin1, boxp, wleft)
      END IF
      CALL CopyToBox(x(:, j), lin1, lc, lc, 0, boxp, wleft)
    END IF

    IF (j .LT. n) THEN
      CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, boxp, wleft)
    END IF
  END DO

  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_DisplayMatrix

END MODULE DisplayString_Method

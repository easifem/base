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
MODULE DisplayInt16_Method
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
USE GlobalData, ONLY: INT16
IMPLICIT NONE
PRIVATE

PUBLIC DisplayValue
PUBLIC ToString

INTERFACE DisplayValue
  MODULE PROCEDURE obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5, obj_DisplayValue6
END INTERFACE

INTERFACE ToString
  MODULE PROCEDURE obj_ToString1, obj_ToString2, obj_ToString3, &
    obj_ToString4
END INTERFACE

! integer, parameter :: byt2 = selected_int_kind(4)
INTEGER, PARAMETER :: byt2 = INT16

CONTAINS

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

! Displays the 2-byte integer scalar `x` without a title.
! It calls `obj_DisplayValue2` with the style `"left"`.

SUBROUTINE obj_DisplayValue1(x, fmt, advance, sep, trim, unit, zeroas)
  CHARACTER(*), INTENT(IN), OPTIONAL :: fmt, advance, sep, trim, zeroas
  INTEGER(byt2), INTENT(IN) :: x
  INTEGER, INTENT(IN), OPTIONAL :: unit
  CALL obj_DisplayValue2('', x, fmt, advance, sep, 'left', trim, &
                         unit, zeroas)
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

! Displays the 2-byte integer vector `x` without a title.
! It calls `obj_DisplayValue4` with an empty title.

SUBROUTINE obj_DisplayValue3(x, fmt, advance, lbound, sep, style, trim, &
                             unit, orient, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas, orient
  INTEGER(byt2), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL obj_DisplayValue4('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, orient, zeroas)
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

! Displays the 2-byte integer matrix `x` without a title.
! It calls `obj_DisplayValue6` with an empty title.

SUBROUTINE obj_DisplayValue5(x, fmt, advance, lbound, sep, style, trim, &
                             unit, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas
  INTEGER(byt2), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL obj_DisplayValue6('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, zeroas)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

! Displays the 2-byte integer scalar `x` with the title `title`.
! It writes `x` as a 1x1 matrix with `obj_DisplayValue6`.

SUBROUTINE obj_DisplayValue2(title, x, fmt, advance, sep, style, trim, &
                             unit, zeroas)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas
  INTEGER(byt2), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit
  CALL obj_DisplayValue6(title, RESHAPE((/x/), (/1, 1/)), fmt, advance, &
                         sep=sep, style=style, trim=trim, unit=unit, &
                         zeroas=zeroas)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

! Displays the 2-byte integer vector `x` with the title `title`.
! With `orient = "ROW"` it writes `x` as one row,
! otherwise as one column.

SUBROUTINE obj_DisplayValue4(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, orient, zeroas)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas, orient
  INTEGER(byt2), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  TYPE(BoxSettings_) :: SE
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient, zeroas)
  IF (SE%row) THEN
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/1, SIZE(x)/)), SE)
  ELSE
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/SIZE(x), 1/)), SE)
  END IF
END SUBROUTINE obj_DisplayValue4

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue6
!----------------------------------------------------------------------------

! Displays the 2-byte integer matrix `x` with the title `title`.
! It reads the optional arguments into the settings `SE` with
! `GetBoxSettings`, then writes `x` with `obj_DisplayMatrix`.

SUBROUTINE obj_DisplayValue6(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, zeroas)
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  INTEGER(byt2), INTENT(in) :: x(:, :) ! The matrix to be written
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  ! Format edit descriptor to use for each matrix element (e.g.'I4')
  INTEGER, INTENT(in), OPTIONAL :: unit ! Unit to display on
  CHARACTER(*), INTENT(in), OPTIONAL :: advance
  ! 'No' to print next matrix to right of current, otherewise 'Yes'
  CHARACTER(*), INTENT(in), OPTIONAL :: sep
  ! Separator between matrix columns (e.g. ", ")
  CHARACTER(*), INTENT(in), OPTIONAL :: zeroas
  ! Zeros are replaced by this string
  CHARACTER(*), INTENT(in), OPTIONAL :: style
  ! Style(s): See NOTE 1 below
  CHARACTER(*), INTENT(in), OPTIONAL :: trim
  ! 'Auto' (the default) to trim if fmt absent, 'no' for no trimming,
  !                                                ! trimming, 'yes' for trimming
  INTEGER, INTENT(in), OPTIONAL :: LBOUND(:) ! Lower bounds of x
  TYPE(BoxSettings_) :: SE
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, zeroas=zeroas)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue6

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

! Writes the 2-byte integer matrix `x` to a box.
! It finds the edit descriptor and the column widths with
! `obj_FindEditDesc`, then fills the box with `obj_FillBox`.

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(in) :: title
  INTEGER(byt2), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  INTEGER wid(SIZE(x, 2)), nbl(SIZE(x, 2))
  CALL obj_FindEditDesc(x, SE, wid, nbl) ! determine also SE%w
  CALL obj_FillBox(title, x, SE, wid, nbl)
END SUBROUTINE obj_DisplayMatrix

!----------------------------------------------------------------------------
!                                                                obj_FillBox
!----------------------------------------------------------------------------

! Writes the 2-byte integer matrix `x` to a new box, column by column,
! and finishes the box.
! `wid` holds the width of each column and `nbl` the blanks to
! trim on its left.
! Zeros are written as `SE%zas` if it is set.

SUBROUTINE obj_FillBox(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(in) :: title
  INTEGER(byt2), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  INTEGER, INTENT(INOUT) :: wid(:)
  INTEGER, INTENT(INOUT) :: nbl(:)
  CHARACTER(SE%w) :: s(SIZE(x, 1))
  INTEGER :: lin1, j, wleft, m, n, widp(SIZE(wid))
  CHARACTER, POINTER :: boxp(:, :)
  m = SIZE(x, 1)
  n = SIZE(x, 2)
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  DO j = 1, n
    IF (M .GT. 0) WRITE (s, SE%ed) x(:, j)
    IF (SE%LZAS .GT. 0) CALL ReplaceZeroNaNInf(s, SE%zas(1:SE%lzas), &
                                               x(:, j) .EQ. 0)
    CALL CopyToBox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)
    IF (J .LT. N) CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, &
                                    boxp, wleft)
  END DO
  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillBox

!----------------------------------------------------------------------------
!                                                           obj_FindEditDesc
!----------------------------------------------------------------------------

! Sets the edit descriptor `SE%ed` and the field width `SE%w`,
! unless `fmt` gave the width.
! It returns the width `wid` of each column and the blanks `nbl`
! to trim on its left.
! The columns are trimmed only if `SE%trm` is true.

SUBROUTINE obj_FindEditDesc(x, SE, wid, nbl)
  INTEGER(byt2), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  INTEGER, INTENT(out) :: wid(SIZE(x, 2)), nbl(SIZE(x, 2))

  !! Internal variables
  INTEGER(byt2) :: xmaxv(SIZE(x, 2)), xminv(SIZE(x, 2)), xp, xm
  LOGICAL :: xzero(SIZE(x, 2)), xallz(SIZE(x, 2))
  CHARACTER(22) :: s
  INTEGER :: ww

  IF (SE%W .EQ. 0) THEN
    xp = MAXVAL(x)
    xm = MINVAL(x)
    WRITE (s, '(SS,I0)') xp
    ww = LEN_TRIM(s)
    WRITE (s, '(SS,I0)') xm
    ww = MAX(ww, LEN_TRIM(s))
    SE%w = MAX(SE%lzas, ww)
    CALL ReplaceFormatWidth(SE%ed, ww)

  ELSEIF (SE%W .LT. 0) THEN
    ! obtain max-width of x
    IF (SIZE(x) .EQ. 0) THEN
      SE%ed = '()'
      SE%w = 0
      wid = 0
      RETURN
    END IF
    xp = MAXVAL(x)
    xm = MINVAL(x)
    WRITE (s, '(SS,I0)') xp; ww = LEN_TRIM(s)
    WRITE (s, '(SS,I0)') xm; ww = MAX(ww, LEN_TRIM(s))
    ww = MAX(SE%lzas, ww)
    SE%ed = '(SS,Ixx)'
    WRITE (SE%ed(6:7), '(SS,I2)') ww
    SE%w = ww
  END IF
  IF (SE%trm) THEN
    xmaxv = MAXVAL(x, 1) ! max in each column
    xminv = MINVAL(x, 1) ! min
    xzero = ANY(X .EQ. 0_BYT2, 1) ! true where column has some zeros
    xallz = ALL(X .EQ. 0_BYT2, 1) ! true where column has only zeros
    CALL obj_GetEditWidth(xmaxv, xminv, xzero, xallz, SE, wid, nbl)
  ELSE
    wid = SE%w
    nbl = 0
  END IF
END SUBROUTINE obj_FindEditDesc

!----------------------------------------------------------------------------
!                                                           obj_GetEditWidth
!----------------------------------------------------------------------------

! Returns the width `wid` of each column and the blanks `nbl` to
! trim on its left.
! It writes the largest and the smallest entry of each column
! with `SE%ed` and keeps the wider one.
! A column with zeros is at least as wide as `SE%zas`.

SUBROUTINE obj_GetEditWidth(xmaxv, xminv, xzero, xallz, SE, wid, nbl)
  INTEGER(byt2), INTENT(in) :: xmaxv(:), xminv(:)
  LOGICAL, INTENT(in) :: xzero(:), xallz(:)
  ! True for columns with some/all zeros
  TYPE(BoxSettings_), INTENT(in) :: SE ! Settings
  INTEGER, INTENT(out) :: wid(:) ! Widths of columns
  INTEGER, INTENT(out) :: nbl(:) ! n of blanks to peel from left (w-wid)
  CHARACTER(SE%w) :: stmax(SIZE(xmaxv)), stmin(SIZE(xmaxv))
  INTEGER w
  w = SE%w
  WRITE (stmax, SE%ed) xmaxv
  WRITE (stmin, SE%ed) xminv
  nbl = MOD(VERIFY(stmin, ' ') + w, w + 1) ! loc. of first nonblank
  nbl = MIN(nbl, MOD(VERIFY(stmax, ' ') + w, w + 1))
  wid = w - nbl
  IF (SE%LZAS .GT. 0) THEN
    wid = MERGE(SE%lzas, wid, xallz)
    wid = MAX(wid, MERGE(SE%lzas, 0, xzero))
    nbl = w - wid
  END IF
END SUBROUTINE obj_GetEditWidth

! ********* 2-BYTE INTEGER ToString PROCEDURES *********

!----------------------------------------------------------------------------
!                                                              obj_ToString3
!----------------------------------------------------------------------------

! Returns the 2-byte integer scalar `x` as a string, written with the
! integer format `ifmt` of `SetToStringSettings`.

FUNCTION obj_ToString3(x) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x
  CHARACTER(obj_GetStringLength((/x/), tosset0%ifmt)) :: st
  st = obj_ToString2((/x/), tosset0%ifmt)
END FUNCTION obj_ToString3

!----------------------------------------------------------------------------
!                                                              obj_ToString4
!----------------------------------------------------------------------------

! Returns the 2-byte integer scalar `x` as a string, written with the
! format `fmt`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString4(x, fmt) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetStringLength((/x/), fmt)) :: st
  st = obj_ToString2((/x/), fmt)
END FUNCTION obj_ToString4

!----------------------------------------------------------------------------
!                                                              obj_ToString1
!----------------------------------------------------------------------------

! Returns the 2-byte integer vector `x` as one string, written with the
! integer format `ifmt` of `SetToStringSettings`.
! The entries are separated by the separator of `SetToStringSettings`.

FUNCTION obj_ToString1(x) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(obj_GetStringLength(x, tosset0%ifmt)) :: st
  st = obj_ToString2(x, tosset0%ifmt)
END FUNCTION obj_ToString1

!----------------------------------------------------------------------------
!                                                              obj_ToString2
!----------------------------------------------------------------------------

! Returns the 2-byte integer vector `x` as one string, written with the
! format `fmt`.
! The entries are separated by the separator of `SetToStringSettings`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString2(x, fmt) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetStringLength(x, fmt)) :: st
  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  INTEGER :: w, d
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; st = errormsg; RETURN; END IF
  WRITE (sa, fmt1) x
  IF (tosset0%TRIMB .EQ. 'YES' .OR. W .EQ. 0) sa = ADJUSTL(sa)
  CALL JoinStrings(sa, st)
END FUNCTION obj_ToString2

!----------------------------------------------------------------------------
!                                                        obj_GetStringLength
!----------------------------------------------------------------------------

! Returns the length of the string that `obj_ToString2` makes
! from `x` and `fmt`.

PURE FUNCTION obj_GetStringLength(x, fmt) RESULT(wtot)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  INTEGER :: wtot, w, d
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; wtot = LEN(errormsg); RETURN; END IF
  WRITE (sa, fmt1) x
  IF (tosset0%TRIMB .EQ. 'YES' .OR. W .EQ. 0) sa = ADJUSTL(sa)
  wtot = SUM(LEN_TRIM(sa)) + (SIZE(x) - 1) * (tosset0%seplen)
END FUNCTION obj_GetStringLength

!----------------------------------------------------------------------------
!                                                  obj_GetMaxWidthFromFormat
!----------------------------------------------------------------------------

! Returns the field width of one entry of `x` with the format
! `fmt`.
! If `fmt` has no width or width 0, it is the width of the
! largest or the smallest entry.

PURE FUNCTION obj_GetMaxWidthFromFormat(x, fmt) RESULT(w)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(RANGE(x) + 2) sx(2)
  INTEGER w, d
  LOGICAL gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LE. 0) THEN
    WRITE (sx, '(SS,I0)') MAXVAL(x), MINVAL(x)
    w = MAXVAL(LEN_TRIM(sx))
  END IF
END FUNCTION obj_GetMaxWidthFromFormat
! ************************************* END OF 2-BYTE INTEGER PROCEDURES ******************************************

END MODULE DisplayInt16_Method

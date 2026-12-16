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
MODULE DisplayReal32_Method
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
USE GlobalData, ONLY: REAL32
IMPLICIT NONE
PRIVATE

PUBLIC DisplayValue
PUBLIC ToString

!----------------------------------------------------------------------------
!                                                               DisplayValue
!----------------------------------------------------------------------------

INTERFACE DisplayValue
  MODULE PROCEDURE obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5, obj_DisplayValue6, &
    obj_DisplayValue7, obj_DisplayValue8, obj_DisplayValue9, &
    obj_DisplayValue10, obj_DisplayValue11, obj_DisplayValue12
END INTERFACE DisplayValue

!----------------------------------------------------------------------------
!                                                                   ToString
!----------------------------------------------------------------------------

INTERFACE ToString
  MODULE PROCEDURE obj_ToString1, obj_ToString2, obj_ToString3, &
    obj_ToString4, obj_ToString5, obj_ToString6, obj_ToString7, &
    obj_ToString8
END INTERFACE ToString

INTEGER, PARAMETER :: sngl = REAL32

CONTAINS

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

! Displays the single precision real scalar `x` without a title.
! It calls `obj_DisplayValue2` with the style `"left"`.

SUBROUTINE obj_DisplayValue1(x, fmt, advance, digmax, sep, trim, unit, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, trim, zeroas
  REAL(sngl), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax
  CALL obj_DisplayValue2('', x, fmt, advance, digmax, sep, 'left', trim, &
                         unit, zeroas)
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

! Displays the single precision real vector `x` without a title.
! It calls `obj_DisplayValue4` with an empty title.

SUBROUTINE obj_DisplayValue3(x, fmt, advance, digmax, lbound, sep, style, &
                             trim, unit, orient, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas, orient
  REAL(sngl), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:), digmax
  CALL obj_DisplayValue4('', x, fmt, advance, digmax, lbound, sep, style, &
                         trim, unit, orient, zeroas)
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

! Displays the single precision real matrix `x` without a title.
! It calls `obj_DisplayValue6` with an empty title.

SUBROUTINE obj_DisplayValue5(x, fmt, advance, lbound, sep, style, trim, &
                             unit, digmax, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas
  REAL(sngl), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax, LBOUND(:)
  CALL obj_DisplayValue6('', x, fmt, advance, digmax, lbound, sep, style, &
                         trim, unit, zeroas)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

! Displays the single precision real scalar `x` with the title `title`.
! It writes `x` as a 1x1 matrix with `obj_DisplayValue6`.

SUBROUTINE obj_DisplayValue2(title, x, fmt, advance, digmax, sep, style, &
                             trim, unit, zeroas)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas
  REAL(sngl), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax
  CALL obj_DisplayValue6(title, RESHAPE((/x/), (/1, 1/)), fmt, advance, &
                         digmax, sep=sep, style=style, trim=trim, &
                         unit=unit, zeroas=zeroas)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

! Displays the single precision real vector `x` with the title `title`.
! With `orient = "ROW"` it writes `x` as one row,
! otherwise as one column.

SUBROUTINE obj_DisplayValue4(title, x, fmt, advance, digmax, lbound, sep, &
                             style, trim, unit, orient, zeroas)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas, orient
  REAL(sngl), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:), digmax
  TYPE(BoxSettings_) :: SE
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient, zeroas, digmax)
  IF (SE%row) THEN
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/1, SIZE(x)/)), SE)
  ELSE
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/SIZE(x), 1/)), SE)
  END IF
END SUBROUTINE obj_DisplayValue4

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue6
!----------------------------------------------------------------------------

! Displays the single precision real matrix `x` with the title `title`.
! It reads the optional arguments into the settings `SE` with
! `GetBoxSettings`, then writes `x` with `obj_DisplayMatrix`.

SUBROUTINE obj_DisplayValue6(title, x, fmt, advance, digmax, lbound, sep, &
                             style, trim, unit, zeroas)
  CHARACTER(*), INTENT(in) :: title
  !! The title to use for the matrix
  REAL(sngl), INTENT(in) :: x(:, :)
  !! The matrix to be written
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  !! Editdit descriptor to use for each matrix element (e.g. 'F5.2')
  INTEGER, INTENT(in), OPTIONAL :: unit
  !! Unit to display on
  INTEGER, INTENT(in), OPTIONAL :: digmax
  !! Nbr of significant digits for largest abs value in x
  CHARACTER(*), INTENT(in), OPTIONAL :: advance
  !! 'No' to print next matrix to right of current, otherewise 'Yes'
  CHARACTER(*), INTENT(in), OPTIONAL :: sep
  !! Separator between matrix columns (e.g. ", ")
  CHARACTER(*), INTENT(in), OPTIONAL :: zeroas
  !! Zeros are replaced with this string if it is not empty
  CHARACTER(*), INTENT(in), OPTIONAL :: style
  !! Style(s): See NOTE 1 below
  CHARACTER(*), INTENT(in), OPTIONAL :: trim
  !! 'Auto' (the default) to trim if fmt absent, 'no' for no
  !! trimming, 'yes' for trimming
  INTEGER, INTENT(in), OPTIONAL :: LBOUND(:)
  !! Lower bounds of x
  TYPE(BoxSettings_) :: SE

  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, zeroas=zeroas, digmax=digmax)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue6

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

! Writes the single precision real matrix `x` to a box.
! It finds the edit descriptor and the column widths with
! `obj_FindEditDesc`, then fills the box with `obj_FillBox`.

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(in) :: title
  REAL(sngl), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  INTEGER wid(SIZE(x, 2)), nbl(SIZE(x, 2))
  CALL obj_FindEditDesc(x, SE, wid, nbl)
  ! determine also SE%w
  CALL obj_FillBox(title, x, SE, wid, nbl)
END SUBROUTINE obj_DisplayMatrix

!----------------------------------------------------------------------------
!                                                                obj_FillBox
!----------------------------------------------------------------------------

! Writes the single precision real matrix `x` to a new box, column by column,
! and finishes the box.
! `wid` holds the width of each column and `nbl` the blanks to
! trim on its left.
! Zeros are written as `SE%zas` if it is set.
! NaN, Inf and -Inf are written as `NaN`, `+Inf` and `-Inf`.

SUBROUTINE obj_FillBox(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(in) :: title ! title
  REAL(sngl), INTENT(in) :: x(:, :) ! item
  TYPE(BoxSettings_), INTENT(INOUT) :: SE ! settings
  INTEGER, INTENT(INOUT) :: wid(:) ! widths of columns
  INTEGER, INTENT(INOUT) :: nbl(:) ! number of blanks to trim from left
  CHARACTER(SE%w) :: s(SIZE(x, 1))
  INTEGER :: lin1, j, wleft, m, n, widp(SIZE(wid))
  CHARACTER, POINTER :: boxp(:, :)
  REAL(sngl) :: xj(SIZE(x, 1)), h
  m = SIZE(x, 1)
  n = SIZE(x, 2)
  h = HUGE(x)
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  DO j = 1, n
    xj = x(:, j)
    IF (M .GT. 0) WRITE (s, SE%ed) xj
    CALL ReplaceZeroNaNInf(s, SE%zas(1:SE%lzas), XJ .EQ. 0, xj .NE. xj, &
                           XJ .LT. -h, XJ .GT. H)
    CALL CopyToBox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)
    IF (J .LT. N) CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, &
                                    boxp, wleft)
  END DO
  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillBox

!----------------------------------------------------------------------------
!                                                  obj_GetMaxWidthFromDigits
!----------------------------------------------------------------------------

! Returns the field width needed to write the finite entries
! of `x` with `F0.d` editing.
! The width is at least 4 if `x` has NaN or Inf.

PURE FUNCTION obj_GetMaxWidthFromDigits(x, d) RESULT(w)
  REAL(sngl), INTENT(in) :: x(:)
  INTEGER, INTENT(in) :: d
  INTEGER expmax, expmin, w
  LOGICAL xfinite(SIZE(x))
  REAL(sngl) xmax, xmin, h
  CHARACTER(12) :: f1, s(2)
  xmin = 0; xmax = 0; h = HUGE(h)
  xfinite = X .EQ. X .AND. X .GE. -h .AND. X .LE. H
  ! neither NaN, Inf nor -Inf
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

! Sets the edit descriptor `SE%ed` and the field width `SE%w`,
! unless `fmt` gave the width.
! Without `fmt` it chooses F or ES editing from the exponents of
! the largest and the smallest finite entry, for `SE%dmx`
! significant digits.
! It returns the width `wid` of each column and the blanks `nbl`
! to trim on its left.
! The columns are trimmed only if `SE%trm` is true.
! The block marked `(*)` widens an F field if an entry written
! with it overflows.

SUBROUTINE obj_FindEditDesc(x, SE, wid, nbl)
  REAL(sngl), INTENT(in) :: x(:, :) ! Item to be written
  TYPE(BoxSettings_), INTENT(INOUT) :: SE ! Settings
  INTEGER, INTENT(out) :: wid(SIZE(x, 2)) ! Widths of individual columns
  INTEGER, INTENT(out) :: nbl(SIZE(x, 2))
  ! Blanks to trim from left of individual columns
  INTEGER :: expmax, expmin, ww, dd, dmx
  REAL(sngl) xmaxv(SIZE(x, 2)), xminv(SIZE(x, 2)), xp, xm, h
  CHARACTER(14) :: f1
  ! could be ES99.89E4; default is ES14.05E4
  CHARACTER(99) s
  LOGICAL xzero(SIZE(x, 2)), xallz(SIZE(x, 2)), xfinite(SIZE(x, 1), &
                                                        SIZE(x, 2)), &
    xnonn(SIZE(x, &
               2)), &
    xalln(SIZE(x, &
               2))
  !
  ! Set f1 here; an initial value would make it SAVE (shared by threads)
  f1 = '(SS,ESxx.xxE4)'
  dmx = SE%dmx
  h = HUGE(h)
  xfinite = X .EQ. X .AND. X .GE. -h .AND. X .LE. H
  ! neither NaN, Inf nor -Inf
  IF (SE%W .EQ. 0) THEN ! Edit descriptor 'F0.d' specified
    ww = obj_GetMaxWidthFromDigits(RESHAPE(x, (/SIZE(x)/)), SE%d) &
         + GetScaleWidth(SE%ed)
    IF (SE%LZAS .GT. 0 .AND. ANY(X .EQ. 0._SNGL)) ww = MAX(ww, SE%lzas)
    CALL ReplaceFormatWidth(SE%ed, ww)
    SE%w = ww
  ELSEIF (SE%W .LT. 0) THEN ! No edit descriptor specified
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
      WRITE (s, f1) xp; READ (s(dmx + 4:dmx + 8), '(I5)') expmax
      WRITE (s, f1) xm; READ (s(dmx + 4:dmx + 8), '(I5)') expmin
      CALL FindRealEditDesc(expmax, expmin, dmx, SE%ed, ww, &
                            dd, XM .GE. 0)
      IF (.NOT. ALL(xfinite)) ww = MAX(ww, 4)
      IF (SE%LZAS .GT. 0 .AND. ANY(X .EQ. 0._SNGL)) ww = &
        MAX(ww, SE%lzas)
      IF (SE%ed(5:5) .EQ. 'F') THEN ! (*)
        WRITE (s, SE%ed) xp; IF (s(1:1) .EQ. '*') ww = ww + 1
        WRITE (s, SE%ed) xm; IF (s(1:1) .EQ. '*') ww = ww + 1
        WRITE (SE%ed(6:10), '(SS,I2,".",I2)') ww, dd
      END IF
    ELSE
      ww = 4
      SE%ed = '(F4.0)'
    END IF
    SE%w = ww
  END IF
  IF (SE%trm) THEN
    xmaxv = MAXVAL(x, 1, mask=xfinite) ! max in each column
    xminv = MINVAL(x, 1, mask=xfinite) ! min
    xzero = ANY(X .EQ. 0._SNGL, 1) ! true where column has some zeros
    xallz = ALL(X .EQ. 0._SNGL, 1) ! true where column has only zeros
    xnonn = ANY(X .GT. H .OR. X .LT. -h .OR. x .NE. x, 1)
    ! true where column has some nonnormals (inf, -inf, nan)
    xalln = ALL(X .GT. H .OR. X .LT. -h .OR. x .NE. x, 1)
    ! true where column has only nonnormals (inf, -inf, nan)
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

! Returns the width `wid` of each column and the blanks `nbl` to
! trim on its left.
! It writes the largest and the smallest entry of each column
! with `SE%ed` and keeps the wider one.
! A column with zeros is at least as wide as `SE%zas`.
! A column with NaN or Inf is at least 4 wide.

SUBROUTINE obj_GetEditWidth(xmaxv, xminv, xzero, xallz, xnonn, xalln, &
                            SE, wid, nbl)
  REAL(sngl), INTENT(in) :: xmaxv(:), xminv(:)
  ! max and min values in each column
  LOGICAL, INTENT(in) :: xzero(:), xallz(:)
  ! true for columns with some/all zeros
  LOGICAL, INTENT(in) :: xnonn(:), xalln(:)
  ! true for columns with some/all nonnormals
  TYPE(BoxSettings_), INTENT(in) :: SE ! settings
  INTEGER, INTENT(out) :: wid(:) ! widths of columns
  INTEGER, INTENT(out) :: nbl(:)
  ! number of blanks to peel from left (w-wid)
  CHARACTER(SE%w) :: stmax(SIZE(xmaxv)), stmin(SIZE(xmaxv))
  INTEGER w
  w = SE%w
  WRITE (stmin, SE%ed) xminv
  WRITE (stmax, SE%ed) xmaxv
  nbl = MOD(VERIFY(stmin, ' ') + w, w + 1) ! loc. of first nonblank
  nbl = MIN(nbl, MOD(VERIFY(stmax, ' ') + w, w + 1))
  IF (SE%gedit) THEN
    wid = w
  ELSE
    wid = LEN_TRIM(ADJUSTL(stmin))
    wid = MAX(wid, LEN_TRIM(ADJUSTL(stmax)))
  END IF
  IF (SE%LZAS .GT. 0) THEN
    wid = MERGE(SE%lzas, wid, xallz)
    wid = MAX(wid, MERGE(SE%lzas, 0, xzero))
  END IF
  wid = MERGE(4, wid, xalln)
  wid = MAX(wid, MERGE(4, 0, xnonn))
  nbl = w - wid
END SUBROUTINE obj_GetEditWidth

! ******** ToString snglRUPLE PRECISION PROCEDURES ***********

!----------------------------------------------------------------------------
!                                                              obj_ToString3
!----------------------------------------------------------------------------

! Returns the single precision real scalar `x` as a string, written with the
! real format `rfmt` of `SetToStringSettings`.

FUNCTION obj_ToString3(x) RESULT(st)
  REAL(sngl), INTENT(in) :: x
  CHARACTER(obj_GetStringLength((/x/), tosset0%rfmt)) :: st
  st = obj_ToString2((/x/), tosset0%rfmt)
END FUNCTION obj_ToString3

!----------------------------------------------------------------------------
!                                                              obj_ToString4
!----------------------------------------------------------------------------

! Returns the single precision real scalar `x` as a string, written with the
! format `fmt`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString4(x, fmt) RESULT(st)
  REAL(sngl), INTENT(in) :: x
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetStringLength((/x/), fmt)) :: st
  st = obj_ToString2((/x/), fmt)
END FUNCTION obj_ToString4

!----------------------------------------------------------------------------
!                                                              obj_ToString1
!----------------------------------------------------------------------------

! Returns the single precision real vector `x` as one string, written with the
! real format `rfmt` of `SetToStringSettings`.
! The entries are separated by the separator of `SetToStringSettings`.

FUNCTION obj_ToString1(x) RESULT(st)
  REAL(sngl), INTENT(in) :: x(:)
  CHARACTER(obj_GetStringLength(x, tosset0%rfmt)) :: st
  st = obj_ToString2(x, tosset0%rfmt)
END FUNCTION obj_ToString1

!----------------------------------------------------------------------------
!                                                              obj_ToString2
!----------------------------------------------------------------------------

! Returns the single precision real vector `x` as one string, written with the
! format `fmt`.
! The entries are separated by the separator of `SetToStringSettings`.
! Trailing zeros are trimmed as `SetToStringSettings` says.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString2(x, fmt) RESULT(st)
  REAL(sngl), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetStringLength(x, fmt)) :: st
  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  ! 5 for ReadFormat and 3 for ReplaceFormatWidth
  INTEGER :: w, d, ww
  LOGICAL :: gedit
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN
    st = errormsg
    RETURN
  ELSEIF (W .EQ. 0) THEN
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

! Returns the length of the string that `obj_ToString2` makes
! from `x` and `fmt`.

PURE FUNCTION obj_GetStringLength(x, fmt) RESULT(wtot)
  REAL(sngl), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetMaxWidthFromFormat(x, fmt)) :: sa(SIZE(x))
  INTEGER :: wtot, w, d, ww
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  ! 5 for ReadFormat and 3 for ReplaceFormatWidth
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; wtot = LEN(errormsg); RETURN; END IF
  IF (W .EQ. 0) THEN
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

! Returns the field width of one entry of `x` with the format
! `fmt`.
! Width 0 in `fmt` gives the width from `obj_GetMaxWidthFromDigits`.
! An illegal `fmt` gives 1.

PURE FUNCTION obj_GetMaxWidthFromFormat(x, fmt) RESULT(w)
  REAL(sngl), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  INTEGER w, d
  LOGICAL gedit
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN ! illegal format, use 1
    w = 1
  ELSEIF (W .EQ. 0) THEN
    w = obj_GetMaxWidthFromDigits(x, d) + GetScaleWidth(fmt1)
  END IF
END FUNCTION obj_GetMaxWidthFromFormat

! *************************************** END OF snglRUPLE PRECISION PROCEDURES ***************************************

! *************************************** snglRUPLE PRECISION COMPLEX PROCEDURES **************************************

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue7
!----------------------------------------------------------------------------

! Displays the single precision complex scalar `x` without a title.
! It calls `obj_DisplayValue8` with the style `"left"`.

SUBROUTINE obj_DisplayValue7(x, fmt, fmt_imag, advance, digmax, sep, trim, &
                             unit)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, fmt_imag, &
                                        advance, sep, trim
  COMPLEX(sngl), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax
  CALL obj_DisplayValue8('', x, fmt, fmt_imag, advance, digmax, sep, &
                         'left', trim, unit)
END SUBROUTINE obj_DisplayValue7

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue9
!----------------------------------------------------------------------------

! Displays the single precision complex vector `x` without a title.
! It calls `obj_DisplayValue10` with an empty title.

SUBROUTINE obj_DisplayValue9(x, fmt, fmt_imag, advance, digmax, lbound, sep, &
                             style, trim, unit, orient)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, fmt_imag, advance, sep, &
                                        style, trim, orient
  COMPLEX(sngl), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:), digmax
  CALL obj_DisplayValue10('', x, fmt, fmt_imag, advance, digmax, lbound, &
                          sep, style, trim, unit, orient)
END SUBROUTINE obj_DisplayValue9

!----------------------------------------------------------------------------
!                                                         obj_DisplayValue11
!----------------------------------------------------------------------------

! Displays the single precision complex matrix `x` without a title.
! It calls `obj_DisplayValue12` with an empty title.

SUBROUTINE obj_DisplayValue11(x, fmt, fmt_imag, advance, digmax, lbound, &
                              sep, style, trim, unit)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, fmt_imag, advance, sep, &
                                        style, trim
  COMPLEX(sngl), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax, LBOUND(:)
  CALL obj_DisplayValue12('', x, fmt, fmt_imag, advance, digmax, lbound, &
                          sep, style, trim, unit)
END SUBROUTINE obj_DisplayValue11

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue8
!----------------------------------------------------------------------------

! Displays the single precision complex scalar `x` with the title `title`.
! It writes `x` as a 1x1 matrix with `obj_DisplayValue12`.

SUBROUTINE obj_DisplayValue8(title, x, fmt, fmt_imag, advance, digmax, sep, &
                             style, trim, unit)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, fmt_imag, advance, sep, &
                                        style, trim
  COMPLEX(sngl), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit, digmax
  CALL obj_DisplayValue12(title, RESHAPE((/x/), (/1, 1/)), fmt, fmt_imag, &
                          advance, digmax, sep=sep, style=style, &
                          trim=trim, unit=unit)
END SUBROUTINE obj_DisplayValue8

!----------------------------------------------------------------------------
!                                                         obj_DisplayValue10
!----------------------------------------------------------------------------

! Displays the single precision complex vector `x` with the title `title`.
! With `orient = "ROW"` it writes `x` as one row,
! otherwise as one column.
! `fmt_imag` is the format of the imaginary parts; it needs
! `fmt`.

SUBROUTINE obj_DisplayValue10(title, x, fmt, fmt_imag, advance, digmax, &
                              lbound, sep, style, trim, unit, orient)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, fmt_imag, advance, sep, &
                                        style, trim, orient
  COMPLEX(sngl), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:), digmax
  TYPE(BoxSettings_) SE, SEim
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
    CALL obj_DisplayComplexMatrix(title, RESHAPE(x, (/1, SIZE(x)/)), SE, &
                                  SEim, n=SIZE(x))
  ELSE
    CALL obj_DisplayComplexMatrix(title, RESHAPE(x, (/SIZE(x), 1/)), SE, &
                                  SEim, n=1)
  END IF
END SUBROUTINE obj_DisplayValue10

!----------------------------------------------------------------------------
!                                                         obj_DisplayValue12
!----------------------------------------------------------------------------

! Displays the single precision complex matrix `x` with the title `title`.
! It reads the optional arguments into the settings `SE` with
! `GetBoxSettings`, then writes `x` with `obj_DisplayComplexMatrix`.
! `fmt_imag` is the format of the imaginary parts; it needs
! `fmt`.

SUBROUTINE obj_DisplayValue12(title, x, fmt, fmt_imag, advance, digmax, &
                              lbound, sep, style, trim, unit)
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  COMPLEX(sngl), INTENT(in) :: x(:, :) ! The matrix to be written
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  ! Edit descriptor for each element (real element when fmt_imag &
  !                                                ! is present)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt_imag
  ! Edit descriptor for each imaginary element
  INTEGER, INTENT(in), OPTIONAL :: unit ! Unit to display on
  INTEGER, INTENT(in), OPTIONAL :: digmax
  ! Nbr of significant digits for largest abs value in real(x) &
  !                                                ! and aimag(x)
  CHARACTER(*), INTENT(in), OPTIONAL :: advance
  ! 'No' to print next matrix to right of current, otherewise 'Yes'
  CHARACTER(*), INTENT(in), OPTIONAL :: sep
  ! Separator between matrix columns (e.g. ", ")
  CHARACTER(*), INTENT(in), OPTIONAL :: style
  ! Style(s): See NOTE 1 below
  CHARACTER(*), INTENT(in), OPTIONAL :: trim
  ! 'Auto' (the default) to trim if fmt absent, 'no' for no
  !                                                ! trimming, 'yes' for trimming
  INTEGER, INTENT(in), OPTIONAL :: LBOUND(:) ! Lower bounds of x
  !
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

! Writes the single precision complex matrix `x` to a box.
! It finds the edit descriptor of the real parts with `SE`
! and of the imaginary parts with `SEim`, then fills the box
! with `obj_FillComplexBox`.

SUBROUTINE obj_DisplayComplexMatrix(title, x, SE, SEim, n)
  CHARACTER(*), INTENT(in) :: title
  COMPLEX(sngl), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE, SEim
  INTEGER, INTENT(in) :: n
  INTEGER, DIMENSION(n) :: widre(n), widim(n), nblre(n), nblim(n)
  CALL obj_FindEditDesc(REAL(x), SE, widre, nblre)
  ! determine also SE%w
  CALL obj_FindEditDesc(ABS(AIMAG(x)), SEim, widim, nblim)
  ! determine also SEim%w
  CALL obj_FillComplexBox(title, x, SE, SEim, widre, widim, nblre, nblim, &
                          m=SIZE(x, 1), n=SIZE(x, 2))
END SUBROUTINE obj_DisplayComplexMatrix

!----------------------------------------------------------------------------
!                                                         obj_FillComplexBox
!----------------------------------------------------------------------------

! Writes the single precision complex matrix `x` to a new box, column by column,
! and finishes the box.
! Each entry is written as `a + bi` or `a - bi`.

SUBROUTINE obj_FillComplexBox(title, x, SE, SEim, widre, widim, nblre, &
                              nblim, m, n)
  CHARACTER(*), INTENT(in) :: title
  COMPLEX(sngl), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in) :: m, n, widre(:), widim(:), nblre(:), nblim(:)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE, SEim
  CHARACTER(SE%w) :: s(m)
  CHARACTER(SEim%w) :: sim(m)
  CHARACTER(3) :: sgn(m)
  INTEGER :: lin1, i, j, wleft, wid(n), widp(n)
  CHARACTER, POINTER :: boxp(:, :)
  SE%zas = ''
  SEim%zas = ''
  wid = widre + widim + 4
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  DO j = 1, n
    IF (M .GT. 0) WRITE (s, SE%ed) (REAL(x(i, j)), i=1, m)
    CALL CopyToBox(s, lin1, widre(j), widp(j) - widim(j) - 4, &
                   nblre(j), boxp, wleft)
    DO i = 1, m
      IF (AIMAG(x(i, j)) .LT. 0) THEN; sgn(i) = ' - '; ELSE; sgn(i) &
 = ' + '; END IF
    END DO
    CALL CopyToBox(sgn, lin1, 3, 3, 0, boxp, wleft)
    IF (M .GT. 0) WRITE (sim, SEim%ed) (ABS(AIMAG(x(i, j))), i=1, m)
    CALL CopyToBox(sim, lin1, widim(j), widim(j), nblim(j), &
                   boxp, wleft)
    CALL CopySepToBox('i', m, lin1, boxp, wleft)
    IF (J .LT. N) CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, &
                                    boxp, wleft)
  END DO
  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillComplexBox

! ******* ToString snglRUPLE PRECISION COMPLEX PROCEDURES ********

!----------------------------------------------------------------------------
!                                                              obj_ToString7
!----------------------------------------------------------------------------

! Returns the single precision complex scalar `x` as a string, written with the
! real format `rfmt` of `SetToStringSettings`.

FUNCTION obj_ToString7(x) RESULT(st)
  COMPLEX(sngl), INTENT(in) :: x
  CHARACTER(obj_GetComplexScalarLength(x, tosset0%rfmt)) :: st
  st = obj_ToString6((/x/), tosset0%rfmt)
END FUNCTION obj_ToString7

!----------------------------------------------------------------------------
!                                                              obj_ToString8
!----------------------------------------------------------------------------

! Returns the single precision complex scalar `x` as a string, written with the
! format `fmt`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString8(x, fmt) RESULT(st)
  COMPLEX(sngl), INTENT(in) :: x
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetComplexScalarLength(x, fmt)) :: st
  st = obj_ToString6((/x/), fmt)
END FUNCTION obj_ToString8

!----------------------------------------------------------------------------
!                                                              obj_ToString5
!----------------------------------------------------------------------------

! Returns the single precision complex vector `x` as one string, written with the
! real format `rfmt` of `SetToStringSettings`.
! The entries are separated by the separator of `SetToStringSettings`.

FUNCTION obj_ToString5(x) RESULT(st)
  COMPLEX(sngl), INTENT(in) :: x(:)
  CHARACTER(obj_GetComplexStringLength(x, tosset0%rfmt)) :: st
  st = obj_ToString6(x, tosset0%rfmt)
END FUNCTION obj_ToString5

!----------------------------------------------------------------------------
!                                                              obj_ToString6
!----------------------------------------------------------------------------

! Returns the single precision complex vector `x` as one string, written with the
! format `fmt`.
! Each entry is written as `a + bi` or `a - bi`.
! The entries are separated by the separator of `SetToStringSettings`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString6(x, fmt) RESULT(st)
  COMPLEX(sngl), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetComplexStringLength(x, fmt)) :: st
  ! sar and sai share one length because fmt1 uses one width for both.
  ! x-real(x) instead of aimag(x) to enable the function
  CHARACTER(MAX(obj_GetMaxWidthFromFormat(REAL(x), fmt), &
    & obj_GetMaxWidthFromFormat(ABS(x - REAL(x)), fmt))) :: &
    & sar(SIZE(x)), sai(SIZE(x))
  CHARACTER(1) :: sgn(SIZE(x))
  ! to pass -stand:f95 switch of the ifort compiler.
  INTEGER :: w, d, wr, wi, i
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  ! 5 for ReadFormat and 3 for ReplaceFormatWidth
  REAL(sngl) :: xre(SIZE(x)), xim(SIZE(x)), h
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  xre = REAL(x)
  xim = AIMAG(x)
  h = HUGE(h)
  IF (W .LT. 0) THEN
    st = errormsg
    RETURN
  ELSEIF (W .EQ. 0) THEN
    wr = obj_GetMaxWidthFromDigits(xre, d) + GetScaleWidth(fmt1)
    wi = obj_GetMaxWidthFromDigits(ABS(xim), d) + GetScaleWidth(fmt1)
    CALL ReplaceFormatWidth(fmt1, MAX(wr, wi))
  END IF
  WRITE (sar, fmt1) REAL(x)
  WRITE (sai, fmt1) ABS(AIMAG(x))
  CALL TrimReal(sar, gedit, w)
  CALL TrimReal(sai, gedit, w)
  DO i = 1, SIZE(x); IF (AIMAG(x(i)) .LT. 0) THEN; sgn(i) = '-'; ELSE; &
 sgn(i) = '+'; END IF; END DO
  CALL JoinComplexStrings(sar, sgn, sai, st)
END FUNCTION obj_ToString6

!----------------------------------------------------------------------------
!                                                 obj_GetComplexScalarLength
!----------------------------------------------------------------------------

! Returns the length of the string that `obj_ToString8` makes
! from the scalar `x` and `fmt`.

PURE FUNCTION obj_GetComplexScalarLength(x, fmt) RESULT(wtot)
  COMPLEX(sngl), INTENT(in) :: x
  CHARACTER(*), INTENT(in) :: fmt
  INTEGER :: wtot, w, d
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; wtot = LEN(errormsg); RETURN; END IF
  wtot = obj_GetStringLength((/REAL(x)/), fmt) + &
         obj_GetStringLength((/ABS(AIMAG(x))/), fmt) + 4
END FUNCTION obj_GetComplexScalarLength

!----------------------------------------------------------------------------
!                                                 obj_GetComplexStringLength
!----------------------------------------------------------------------------

! Returns the length of the string that `obj_ToString6` makes
! from `x` and `fmt`.

PURE FUNCTION obj_GetComplexStringLength(x, fmt) RESULT(wtot)
  COMPLEX(sngl), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  INTEGER :: wtot, w, d
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 8) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; wtot = LEN(errormsg); RETURN; END IF
  wtot = obj_GetStringLength(REAL(x), fmt) + &
         obj_GetStringLength(ABS(AIMAG(x)), fmt) + &
         SIZE(x) * 4 - (SIZE(x) - 1) * (tosset0%seplen)
  ! subtract seplen because it has been added twice in obj_GetStringLength
END FUNCTION obj_GetComplexStringLength

END MODULE DisplayReal32_Method

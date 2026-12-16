MODULE DisplayLogical_Method

! Add-on module to DisplayValue_Method to display 1-byte logical items
! (assuming that these have kind = 1)
!
! This module is obtained by copying the section DEFAULT LOGICAL PROCEDURES from
! dispmodule.F90, replacing dlog with log1 and 'default logical' with '1-byte
! logical' (only appears in comments), and adding the DECLARATIONS section below.
!
! Copyright (c) 2008, Kristj�n J�nasson, Dept. of Computer Science, University of
! Iceland (jonasson@hi.is). This software is free. For details see the file README.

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
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PUBLIC DisplayValue
PUBLIC ToString

PRIVATE

INTERFACE DisplayValue
  MODULE PROCEDURE obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5, obj_DisplayValue6
END INTERFACE

INTERFACE ToString
  MODULE PROCEDURE obj_ToString1, obj_ToString2, obj_ToString3, &
    obj_ToString4
END INTERFACE

INTEGER, PARAMETER :: log1 = LGT ! hopefully logical(1) is byte

CONTAINS

! ********************************************** 1-BYTE LOGICAL PROCEDURES *************************************************

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

! Displays the logical scalar `x` without a title.
! It calls `obj_DisplayValue2` with the style `"left"`.

SUBROUTINE obj_DisplayValue1(x, fmt, advance, sep, trim, unit)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, trim
  LOGICAL(log1), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit
  CALL obj_DisplayValue2('', x, fmt, advance, sep, 'left', trim, unit)
END SUBROUTINE obj_DisplayValue1

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

! Displays the logical vector `x` without a title.
! It calls `obj_DisplayValue4` with an empty title.

SUBROUTINE obj_DisplayValue3(x, fmt, advance, lbound, sep, style, trim, &
                             unit, orient)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, orient
  LOGICAL(log1), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL obj_DisplayValue4('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, orient)
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

! Displays the logical matrix `x` without a title.
! It calls `obj_DisplayValue6` with an empty title.

SUBROUTINE obj_DisplayValue5(x, fmt, advance, lbound, sep, style, trim, unit)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, trim
  LOGICAL(log1), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL obj_DisplayValue6('', x, fmt, advance, lbound, sep, style, trim, unit)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

! Displays the logical scalar `x` with the title `title`.
! It writes `x` as a 1x1 matrix with `obj_DisplayValue6`.

SUBROUTINE obj_DisplayValue2(title, x, fmt, advance, sep, style, trim, unit)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, trim
  LOGICAL(log1), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit
  CALL obj_DisplayValue6(title, RESHAPE((/x/), (/1, 1/)), fmt, advance, &
                         sep=sep, style=style, trim=trim, unit=unit)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

! Displays the logical vector `x` with the title `title`.
! With `orient = "ROW"` it writes `x` as one row,
! otherwise as one column.

SUBROUTINE obj_DisplayValue4(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, orient)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, orient
  LOGICAL(log1), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  TYPE(BoxSettings_) :: SE
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient)
  IF (SE%row) THEN
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/1, SIZE(x)/)), SE)
  ELSE
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/SIZE(x), 1/)), SE)
  END IF
END SUBROUTINE obj_DisplayValue4

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue6
!----------------------------------------------------------------------------

! Displays the logical matrix `x` with the title `title`.
! It reads the optional arguments into the settings `SE` with
! `GetBoxSettings`, then writes `x` with `obj_DisplayMatrix`.

SUBROUTINE obj_DisplayValue6(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit)
  CHARACTER(*), INTENT(in) :: title ! The title to use for the matrix
  LOGICAL(log1), INTENT(in) :: x(:, :) ! The matrix to be written
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  ! Format edit descriptor to use for each matrix element (e.g. 'L1')
  INTEGER, INTENT(in), OPTIONAL :: unit ! Unit to display on
  CHARACTER(*), INTENT(in), OPTIONAL :: advance
  ! 'No' to print next matrix to right of current, otherewise 'Yes'
  CHARACTER(*), INTENT(in), OPTIONAL :: sep
  ! Separator between matrix columns (e.g. ", ")
  CHARACTER(*), INTENT(in), OPTIONAL :: style
  ! Style(s): See NOTE 1 below
  CHARACTER(*), INTENT(in), OPTIONAL :: trim
  ! 'Auto' (the default) to trim if fmt absent, 'no' for no trimming,
  !                                                ! 'yes' for trimming
  INTEGER, INTENT(in), OPTIONAL :: LBOUND(:) ! Lower bounds of x
  TYPE(BoxSettings_) :: SE
  !
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue6

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

! Writes the logical matrix `x` to a box.
! Without a width in `fmt`, or with trimming on, each entry is
! one character wide.

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(in) :: title
  LOGICAL(log1), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  INTEGER wid(SIZE(x, 2)), nbl(SIZE(x, 2))
  IF (SE%W .LE. 0 .OR. SE%trm) THEN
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

! Writes the logical matrix `x` to a new box, column by column,
! and finishes the box.
! `wid` holds the width of each column and `nbl` the blanks to
! trim on its left.

SUBROUTINE obj_FillBox(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(in) :: title
  LOGICAL(log1), INTENT(in) :: x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  INTEGER, INTENT(INOUT) :: wid(:)
  INTEGER, INTENT(INOUT) :: nbl(:)
  CHARACTER(SE%w) :: s(SIZE(x, 1))
  INTEGER :: m, n, lin1, i, j, wleft, widp(SIZE(wid))
  CHARACTER, POINTER :: boxp(:, :)
  m = SIZE(x, 1)
  n = SIZE(x, 2)
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  DO j = 1, n
    IF (M .GT. 0) WRITE (s, SE%ed) (x(i, j), i=1, m)
    CALL CopyToBox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)
    IF (J .LT. N) CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, &
                                    boxp, wleft)
  END DO
  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_FillBox

! ********** 1-BYTE LOGICAL ToString PROCEDURES *********

!----------------------------------------------------------------------------
!                                                              obj_ToString3
!----------------------------------------------------------------------------

! Returns the logical scalar `x` as a string, written as `T` or `F`.

FUNCTION obj_ToString3(x) RESULT(st)
  LOGICAL(log1), INTENT(in) :: x
  CHARACTER(1) :: st
  st = obj_ToString2((/x/), 'L1')
END FUNCTION obj_ToString3

!----------------------------------------------------------------------------
!                                                              obj_ToString4
!----------------------------------------------------------------------------

! Returns the logical scalar `x` as a string, written with the
! format `fmt`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString4(x, fmt) RESULT(st)
  LOGICAL(log1), INTENT(in) :: x
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetStringLength((/x/), fmt)) :: st
  st = obj_ToString2((/x/), fmt)
END FUNCTION obj_ToString4

!----------------------------------------------------------------------------
!                                                              obj_ToString1
!----------------------------------------------------------------------------

! Returns the logical vector `x` as one string, each entry written
! as `T` or `F`.
! The entries are separated by the separator of `SetToStringSettings`.

FUNCTION obj_ToString1(x) RESULT(st)
  LOGICAL(log1), INTENT(in) :: x(:)
  CHARACTER(1 + (SIZE(x) - 1) * (1 + tosset0%seplen)) :: st
  st = obj_ToString2(x, 'L1')
END FUNCTION obj_ToString1

!----------------------------------------------------------------------------
!                                                              obj_ToString2
!----------------------------------------------------------------------------

! Returns the logical vector `x` as one string, written with the
! format `fmt`.
! The entries are separated by the separator of `SetToStringSettings`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION obj_ToString2(x, fmt) RESULT(st)
  LOGICAL(log1), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(obj_GetStringLength(x, fmt)) :: st
  CHARACTER(obj_GetMaxWidthFromFormat(fmt)) :: sa(SIZE(x))
  INTEGER :: w, d
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LE. 0) THEN; st = errormsg; RETURN; END IF
  WRITE (sa, fmt1) x
  IF (tosset0%TRIMB .EQ. 'YES') sa = ADJUSTL(sa)
  CALL JoinStrings(sa, st)
END FUNCTION obj_ToString2

!----------------------------------------------------------------------------
!                                                        obj_GetStringLength
!----------------------------------------------------------------------------

! Returns the length of the string that `obj_ToString2` makes
! from `x` and `fmt`.

PURE FUNCTION obj_GetStringLength(x, fmt) RESULT(wtot)
  LOGICAL(log1), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  INTEGER :: wtot, w, d
  LOGICAL :: gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LE. 0) THEN; wtot = LEN(errormsg); RETURN; END IF
  IF (tosset0%TRIMB .EQ. 'YES') wtot = SIZE(x)
  IF (tosset0%TRIMB .EQ. 'NO') wtot = w * SIZE(x)
  wtot = wtot + (SIZE(x) - 1) * (tosset0%seplen)
END FUNCTION obj_GetStringLength

!----------------------------------------------------------------------------
!                                                  obj_GetMaxWidthFromFormat
!----------------------------------------------------------------------------

! Returns the width of the format `fmt`, or 1 if it has no
! width.

PURE FUNCTION obj_GetMaxWidthFromFormat(fmt) RESULT(w)
  CHARACTER(*), INTENT(in) :: fmt
  INTEGER w, d
  LOGICAL gedit
  CHARACTER(LastNonBlank(fmt) + 5) :: fmt1
  CALL ReadFormat(fmt, fmt1, w, d, gedit)
  IF (W .LE. 0) w = 1
END FUNCTION obj_GetMaxWidthFromFormat

END MODULE DisplayLogical_Method

MODULE DISP_I2MOD

! Add-on module to DISPMODULE to display 2-byte integers
! (assuming that these are obtained with selected_int_kind(4))
!
! This module is obtained by copying the section DEFAULT INTEGER PROCEDURES from
! from dispmodule.F90, replacing dint with byt2 and default integer' with 2-byte
! integer (only appears in comments), and adding the DECLARATIONS section below.
!
! Copyright (c) 2008, Kristj�n J�nasson, Dept. of Computer Science, University of
! Iceland (jonasson@hi.is). This software is free. For details see the file README.

! ******************************** DECLARATIONS ********************************************
USE DISPMODULE_UTIL
USE GlobalData, ONLY: INT16
IMPLICIT NONE
PRIVATE

PUBLIC DISP
PUBLIC TOSTRING

INTERFACE disp
  MODULE PROCEDURE disp_s_byt2, disp_ts_byt2, disp_v_byt2, &
    disp_tv_byt2, disp_m_byt2, disp_tm_byt2
END INTERFACE

INTERFACE tostring
  MODULE PROCEDURE tostring_byt2, tostring_f_byt2, tostring_s_byt2, &
    tostring_sf_byt2
END INTERFACE

! integer, parameter :: byt2 = selected_int_kind(4)
INTEGER, PARAMETER :: byt2 = INT16

CONTAINS

! ******************************** 2-BYTE INTEGER PROCEDURES *******************************

!----------------------------------------------------------------------------
!                                                                disp_s_byt2
!----------------------------------------------------------------------------

! Displays the 2-byte integer scalar `x` without a title.
! It calls `disp_ts_byt2` with the style `"left"`.

SUBROUTINE disp_s_byt2(x, fmt, advance, sep, trim, unit, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, trim, zeroas
  INTEGER(byt2), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit
  CALL disp_ts_byt2('', x, fmt, advance, sep, 'left', trim, &
                    unit, zeroas)
END SUBROUTINE disp_s_byt2

!----------------------------------------------------------------------------
!                                                                disp_v_byt2
!----------------------------------------------------------------------------

! Displays the 2-byte integer vector `x` without a title.
! It calls `disp_tv_byt2` with an empty title.

SUBROUTINE disp_v_byt2(x, fmt, advance, lbound, sep, style, trim, unit, &
                       orient, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas, orient
  INTEGER(byt2), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL disp_tv_byt2('', x, fmt, advance, lbound, sep, style, trim, &
                    unit, orient, zeroas)
END SUBROUTINE disp_v_byt2

!----------------------------------------------------------------------------
!                                                                disp_m_byt2
!----------------------------------------------------------------------------

! Displays the 2-byte integer matrix `x` without a title.
! It calls `disp_tm_byt2` with an empty title.

SUBROUTINE disp_m_byt2(x, fmt, advance, lbound, sep, style, trim, &
                       unit, zeroas)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas
  INTEGER(byt2), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL disp_tm_byt2('', x, fmt, advance, lbound, sep, style, trim, &
                    unit, zeroas)
END SUBROUTINE disp_m_byt2

!----------------------------------------------------------------------------
!                                                               disp_ts_byt2
!----------------------------------------------------------------------------

! Displays the 2-byte integer scalar `x` with the title `title`.
! It writes `x` as a 1x1 matrix with `disp_tm_byt2`.

SUBROUTINE disp_ts_byt2(title, x, fmt, advance, sep, style, trim, &
                        unit, zeroas)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas
  INTEGER(byt2), INTENT(in) :: x
  INTEGER, INTENT(in), OPTIONAL :: unit
  CALL disp_tm_byt2(title, RESHAPE((/x/), (/1, 1/)), fmt, advance, &
                    sep=sep, style=style, trim=trim, unit=unit, &
                    zeroas=zeroas)
END SUBROUTINE disp_ts_byt2

!----------------------------------------------------------------------------
!                                                               disp_tv_byt2
!----------------------------------------------------------------------------

! Displays the 2-byte integer vector `x` with the title `title`.
! With `orient = "ROW"` it writes `x` as one row,
! otherwise as one column.

SUBROUTINE disp_tv_byt2(title, x, fmt, advance, lbound, sep, style, &
                        trim, unit, orient, zeroas)
  CHARACTER(*), INTENT(in) :: title
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, zeroas, orient
  INTEGER(byt2), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  TYPE(settings) :: SE
  CALL get_SE(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
              trim, unit, orient, zeroas)
  IF (SE%row) THEN
    CALL disp_byt2(title, RESHAPE(x, (/1, SIZE(x)/)), SE)
  ELSE
    CALL disp_byt2(title, RESHAPE(x, (/SIZE(x), 1/)), SE)
  END IF
END SUBROUTINE disp_tv_byt2

!----------------------------------------------------------------------------
!                                                               disp_tm_byt2
!----------------------------------------------------------------------------

! Displays the 2-byte integer matrix `x` with the title `title`.
! It reads the optional arguments into the settings `SE` with
! `get_SE`, then writes `x` with `disp_byt2`.

SUBROUTINE disp_tm_byt2(title, x, fmt, advance, lbound, sep, style, &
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
  TYPE(settings) :: SE
  CALL get_SE(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
              trim, unit, zeroas=zeroas)
  CALL disp_byt2(title, x, SE)
END SUBROUTINE disp_tm_byt2

!----------------------------------------------------------------------------
!                                                                  disp_byt2
!----------------------------------------------------------------------------

! Writes the 2-byte integer matrix `x` to a box.
! It finds the edit descriptor and the column widths with
! `find_editdesc_byt2`, then fills the box with `tobox_byt2`.

SUBROUTINE disp_byt2(title, x, SE)
  CHARACTER(*), INTENT(in) :: title
  INTEGER(byt2), INTENT(in) :: x(:, :)
  TYPE(settings), INTENT(INOUT) :: SE
  INTEGER wid(SIZE(x, 2)), nbl(SIZE(x, 2))
  CALL find_editdesc_byt2(x, SE, wid, nbl) ! determine also SE%w
  CALL tobox_byt2(title, x, SE, wid, nbl)
END SUBROUTINE disp_byt2

!----------------------------------------------------------------------------
!                                                                 tobox_byt2
!----------------------------------------------------------------------------

! Writes the 2-byte integer matrix `x` to a new box, column by column,
! and finishes the box.
! `wid` holds the width of each column and `nbl` the blanks to
! trim on its left.
! Zeros are written as `SE%zas` if it is set.

SUBROUTINE tobox_byt2(title, x, SE, wid, nbl)
  CHARACTER(*), INTENT(in) :: title
  INTEGER(byt2), INTENT(in) :: x(:, :)
  TYPE(settings), INTENT(INOUT) :: SE
  INTEGER, INTENT(INOUT) :: wid(:)
  INTEGER, INTENT(INOUT) :: nbl(:)
  CHARACTER(SE%w) :: s(SIZE(x, 1))
  INTEGER :: lin1, j, wleft, m, n, widp(SIZE(wid))
  CHARACTER, POINTER :: boxp(:, :)
  m = SIZE(x, 1)
  n = SIZE(x, 2)
  CALL preparebox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  DO j = 1, n
    IF (M .GT. 0) WRITE (s, SE%ed) x(:, j)
    IF (SE%LZAS .GT. 0) CALL replace_zeronaninf(s, SE%zas(1:SE%lzas), &
                                                x(:, j) .EQ. 0)
    CALL copytobox(s, lin1, wid(j), widp(j), nbl(j), boxp, wleft)
    IF (J .LT. N) CALL copyseptobox(SE%sep(1:SE%lsep), m, lin1, &
                                    boxp, wleft)
  END DO
  CALL finishbox(title, SE, boxp)
END SUBROUTINE tobox_byt2

!----------------------------------------------------------------------------
!                                                         find_editdesc_byt2
!----------------------------------------------------------------------------

! Sets the edit descriptor `SE%ed` and the field width `SE%w`,
! unless `fmt` gave the width.
! It returns the width `wid` of each column and the blanks `nbl`
! to trim on its left.
! The columns are trimmed only if `SE%trm` is true.

SUBROUTINE find_editdesc_byt2(x, SE, wid, nbl)
  INTEGER(byt2), INTENT(in) :: x(:, :)
  TYPE(settings), INTENT(INOUT) :: SE
  INTEGER, INTENT(out) :: wid(SIZE(x, 2)), nbl(SIZE(x, 2))
  !
  INTEGER(byt2) xmaxv(SIZE(x, 2)), xminv(SIZE(x, 2)), xp, xm
  LOGICAL xzero(SIZE(x, 2)), xallz(SIZE(x, 2))
  CHARACTER(22) s
  INTEGER ww
  !
  IF (SE%W .EQ. 0) THEN
    xp = MAXVAL(x)
    xm = MINVAL(x)
    WRITE (s, '(SS,I0)') xp; ww = LEN_TRIM(s)
    WRITE (s, '(SS,I0)') xm; ww = MAX(ww, LEN_TRIM(s))
    SE%w = MAX(SE%lzas, ww)
    CALL replace_w(SE%ed, ww)
  ELSEIF (SE%W .LT. 0) THEN ! obtain max-width of x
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
    CALL getwid_byt2(xmaxv, xminv, xzero, xallz, SE, wid, nbl)
  ELSE
    wid = SE%w
    nbl = 0
  END IF
END SUBROUTINE find_editdesc_byt2

!----------------------------------------------------------------------------
!                                                                getwid_byt2
!----------------------------------------------------------------------------

! Returns the width `wid` of each column and the blanks `nbl` to
! trim on its left.
! It writes the largest and the smallest entry of each column
! with `SE%ed` and keeps the wider one.
! A column with zeros is at least as wide as `SE%zas`.

SUBROUTINE getwid_byt2(xmaxv, xminv, xzero, xallz, SE, wid, nbl)
  INTEGER(byt2), INTENT(in) :: xmaxv(:), xminv(:)
  LOGICAL, INTENT(in) :: xzero(:), xallz(:)
  ! True for columns with some/all zeros
  TYPE(settings), INTENT(in) :: SE ! Settings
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
END SUBROUTINE getwid_byt2

! ********* 2-BYTE INTEGER TOSTRING PROCEDURES *********

!----------------------------------------------------------------------------
!                                                            tostring_s_byt2
!----------------------------------------------------------------------------

! Returns the 2-byte integer scalar `x` as a string, written with the
! integer format `ifmt` of `tostring_set`.

FUNCTION tostring_s_byt2(x) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x
  CHARACTER(len_f_byt2((/x/), tosset0%ifmt)) :: st
  st = tostring_f_byt2((/x/), tosset0%ifmt)
END FUNCTION tostring_s_byt2

!----------------------------------------------------------------------------
!                                                           tostring_sf_byt2
!----------------------------------------------------------------------------

! Returns the 2-byte integer scalar `x` as a string, written with the
! format `fmt`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION tostring_sf_byt2(x, fmt) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(len_f_byt2((/x/), fmt)) :: st
  st = tostring_f_byt2((/x/), fmt)
END FUNCTION tostring_sf_byt2

!----------------------------------------------------------------------------
!                                                              tostring_byt2
!----------------------------------------------------------------------------

! Returns the 2-byte integer vector `x` as one string, written with the
! integer format `ifmt` of `tostring_set`.
! The entries are separated by the separator of `tostring_set`.

FUNCTION tostring_byt2(x) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(len_f_byt2(x, tosset0%ifmt)) :: st
  st = tostring_f_byt2(x, tosset0%ifmt)
END FUNCTION tostring_byt2

!----------------------------------------------------------------------------
!                                                            tostring_f_byt2
!----------------------------------------------------------------------------

! Returns the 2-byte integer vector `x` as one string, written with the
! format `fmt`.
! The entries are separated by the separator of `tostring_set`.
! An illegal `fmt` gives `"Illegal format"`.

FUNCTION tostring_f_byt2(x, fmt) RESULT(st)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(len_f_byt2(x, fmt)) :: st
  CHARACTER(widthmax_byt2(x, fmt)) :: sa(SIZE(x))
  INTEGER :: w, d
  LOGICAL :: gedit
  CHARACTER(nnblk(fmt) + 5) :: fmt1
  CALL readfmt(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; st = errormsg; RETURN; END IF
  WRITE (sa, fmt1) x
  IF (tosset0%TRIMB .EQ. 'YES' .OR. W .EQ. 0) sa = ADJUSTL(sa)
  CALL tostring_get(sa, st)
END FUNCTION tostring_f_byt2

!----------------------------------------------------------------------------
!                                                                 len_f_byt2
!----------------------------------------------------------------------------

! Returns the length of the string that `tostring_f_byt2` makes
! from `x` and `fmt`.

PURE FUNCTION len_f_byt2(x, fmt) RESULT(wtot)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(widthmax_byt2(x, fmt)) :: sa(SIZE(x))
  INTEGER :: wtot, w, d
  LOGICAL :: gedit
  CHARACTER(nnblk(fmt) + 5) :: fmt1
  CALL readfmt(fmt, fmt1, w, d, gedit)
  IF (W .LT. 0) THEN; wtot = LEN(errormsg); RETURN; END IF
  WRITE (sa, fmt1) x
  IF (tosset0%TRIMB .EQ. 'YES' .OR. W .EQ. 0) sa = ADJUSTL(sa)
  wtot = SUM(LEN_TRIM(sa)) + (SIZE(x) - 1) * (tosset0%seplen)
END FUNCTION len_f_byt2

!----------------------------------------------------------------------------
!                                                              widthmax_byt2
!----------------------------------------------------------------------------

! Returns the field width of one entry of `x` with the format
! `fmt`.
! If `fmt` has no width or width 0, it is the width of the
! largest or the smallest entry.

PURE FUNCTION widthmax_byt2(x, fmt) RESULT(w)
  INTEGER(byt2), INTENT(in) :: x(:)
  CHARACTER(*), INTENT(in) :: fmt
  CHARACTER(RANGE(x) + 2) sx(2)
  INTEGER w, d
  LOGICAL gedit
  CHARACTER(nnblk(fmt) + 5) :: fmt1
  CALL readfmt(fmt, fmt1, w, d, gedit)
  IF (W .LE. 0) THEN
    WRITE (sx, '(SS,I0)') MAXVAL(x), MINVAL(x)
    w = MAXVAL(LEN_TRIM(sx))
  END IF
END FUNCTION widthmax_byt2
! ************************************* END OF 2-BYTE INTEGER PROCEDURES ******************************************

END MODULE DISP_I2MOD

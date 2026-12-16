! Add-on module to DisplayValue_Method to display selected_real_kind(25) reals
! (these are probably 16 bytes and possibly snglruple precision)
!
! This module is obtained by
! copying the section SINGLE PRECSION PROCEDURES
! from
! dispmodule.F90, replacing sngl with sngl,
! single withe snglruple (only appears
! in comments) and cplx with cplx,
! adding a DECLARATIONS section, and defining
! the constant sngl as selected_real_kind(25).
!
! Copyright (c) 2008, Kristj�n J�nasson, Dept. of Computer Science,
! University of
! Iceland (jonasson@hi.is).
! This software is free. For details see the file README.

MODULE DisplayString_Method
USE DisplayBoxUtility, ONLY: BoxSettings_
USE DisplayBoxUtility, ONLY: CopySepToBox
USE DisplayBoxUtility, ONLY: CopyToBox
USE DisplayBoxUtility, ONLY: FinishBox
USE DisplayBoxUtility, ONLY: GetBoxSettings
USE DisplayBoxUtility, ONLY: PrepareBox
IMPLICIT NONE
PRIVATE
PUBLIC DisplayValue

INTERFACE DisplayValue
  MODULE PROCEDURE obj_DisplayValue1, obj_DisplayValue2, obj_DisplayValue3, &
    obj_DisplayValue4, obj_DisplayValue5
END INTERFACE DisplayValue

CONTAINS

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue2
!----------------------------------------------------------------------------

! Displays the character vector `x` without a title.
! It calls `obj_DisplayValue3` with an empty title.

SUBROUTINE obj_DisplayValue2(x, fmt, advance, lbound, sep, style, trim, &
                             unit, orient)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, orient
  CHARACTER(*), INTENT(in) :: x(:)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL obj_DisplayValue3('', x, fmt, advance, lbound, sep, style, trim, &
                         unit, orient)
END SUBROUTINE obj_DisplayValue2

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue4
!----------------------------------------------------------------------------

! Displays the character matrix `x` without a title.
! It calls `obj_DisplayValue5` with an empty title.

SUBROUTINE obj_DisplayValue4(x, fmt, advance, lbound, sep, style, trim, unit)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, trim
  CHARACTER(*), INTENT(in) :: x(:, :)
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  CALL obj_DisplayValue5('', x, fmt, advance, lbound, sep, style, trim, unit)
END SUBROUTINE obj_DisplayValue4

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue1
!----------------------------------------------------------------------------

! Displays the character scalar `x` with the title `title`.
! Both are optional: with only one of them, that string is
! displayed without a title.

SUBROUTINE obj_DisplayValue1(title, x, fmt, advance, sep, style, trim, unit)
  CHARACTER(*), INTENT(in), OPTIONAL :: title, x, fmt, advance, sep, &
                                        style, trim
  CHARACTER(0) empty(1, 0)
  INTEGER, INTENT(in), OPTIONAL :: unit
  empty = ''
  IF (PRESENT(title) .AND. PRESENT(x)) THEN
    CALL obj_DisplayScalarString(title, x, fmt, advance, sep=sep, &
                                 style=style, trim=trim, unit=unit)
  ELSEIF (PRESENT(x)) THEN
    CALL obj_DisplayScalarString('', x, fmt, advance, sep=sep, &
                                 style='left', trim=trim, unit=unit)
  ELSEIF (PRESENT(title)) THEN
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

! Displays the character scalar `x` with the title `title`
! as a 1x1 matrix.
! It exists to work around a gfortran bug with `RESHAPE` of
! scalar strings in calls of `obj_DisplayValue5`.

SUBROUTINE obj_DisplayScalarString(title, x, fmt, advance, sep, style, &
                                   trim, unit)
  CHARACTER(*), INTENT(in) :: title, x, fmt, advance, sep, style, trim
  OPTIONAL fmt, advance, sep, style, trim
  INTEGER, INTENT(in), OPTIONAL :: unit
  CHARACTER(LEN(x)) :: xm(1, 1)
  xm(1, 1) = x
  CALL obj_DisplayValue5(title, xm, fmt, advance, sep=sep, style=style, &
                         trim=trim, unit=unit)
END SUBROUTINE obj_DisplayScalarString

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue3
!----------------------------------------------------------------------------

! Displays the character vector `x` with the title `title`.
! With `orient = "ROW"` it writes `x` as one row,
! otherwise as one column.

SUBROUTINE obj_DisplayValue3(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit, orient)
  CHARACTER(*), INTENT(in) :: title, x(:)
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt, advance, sep, style, &
                                        trim, orient
  INTEGER, INTENT(in), OPTIONAL :: unit, LBOUND(:)
  TYPE(BoxSettings_) :: SE
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit, orient)
  IF (SE%row) THEN
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/1, SIZE(x)/)), SE)
  ELSE
    CALL obj_DisplayMatrix(title, RESHAPE(x, (/SIZE(x), 1/)), SE)
  END IF
END SUBROUTINE obj_DisplayValue3

!----------------------------------------------------------------------------
!                                                          obj_DisplayValue5
!----------------------------------------------------------------------------

! Displays the character matrix `x` with the title `title`.
! It reads the optional arguments into the settings `SE` with
! `GetBoxSettings`, then writes `x` with `obj_DisplayMatrix`.

SUBROUTINE obj_DisplayValue5(title, x, fmt, advance, lbound, sep, style, &
                             trim, unit)
  CHARACTER(*), INTENT(in) :: title
  ! The title to use for the matrix
  CHARACTER(*), INTENT(in) :: x(:, :)
  ! The matrix to be written
  CHARACTER(*), INTENT(in), OPTIONAL :: fmt
  ! Format edit descriptor to use for each matrix element (e.g.'A4')
  INTEGER, INTENT(in), OPTIONAL :: unit ! Unit to display on
  CHARACTER(*), INTENT(in), OPTIONAL :: advance
  ! 'No' to print next matrix to right of current, otherewise 'Yes'
  CHARACTER(*), INTENT(in), OPTIONAL :: sep
  ! Separator between matrix columns (e.g. ", ")
  CHARACTER(*), INTENT(in), OPTIONAL :: style
  ! Style(s): see NOTE 1 below
  CHARACTER(*), INTENT(in), OPTIONAL :: trim
  ! 'Auto' (the default) to trim if fmt absent, 'no' for no
  !                                                ! trimming, 'yes' for trimming
  INTEGER, INTENT(in), OPTIONAL :: LBOUND(:) ! Lower bounds of x
  !
  TYPE(BoxSettings_) :: SE
  CALL GetBoxSettings(SE, title, SHAPE(x), fmt, advance, lbound, sep, style, &
                      trim, unit)
  CALL obj_DisplayMatrix(title, x, SE)
END SUBROUTINE obj_DisplayValue5

!----------------------------------------------------------------------------
!                                                          obj_DisplayMatrix
!----------------------------------------------------------------------------

! Writes the character matrix `x` to a new box and finishes
! the box.
! With trimming on, the blanks at both ends of each column are
! removed.
! A format narrower than `x` keeps the leftmost characters, as
! `A` editing does.

SUBROUTINE obj_DisplayMatrix(title, x, SE)
  CHARACTER(*), INTENT(in) :: title, x(:, :)
  TYPE(BoxSettings_), INTENT(INOUT) :: SE
  CHARACTER, POINTER :: boxp(:, :)
  INTEGER :: m, n, j, lin1, wleft, lx, w, lc
  INTEGER, DIMENSION(SIZE(x, 2)) :: wid, nbl, n1, n2, widp
  m = SIZE(x, 1)
  n = SIZE(x, 2)
  lx = LEN(x)
  w = SE%w
  IF (W .LE. 0) w = lx
  ! Number of characters copied without trimming. A short fmt (w < lx)
  ! keeps the leftmost w characters, as Fortran A editing does.
  lc = MIN(lx, w)
  IF (SE%trm .AND. SIZE(x) .GT. 0) THEN
    n1 = MINVAL(MOD(VERIFY(x, ' ') - w - 1, w + 1), 1) + w + 1
    n2 = MAXVAL(VERIFY(x, ' ', back=.TRUE.), 1)
    wid = n2 - n1 + 1
    nbl = w - wid
  ELSE
    n1 = 1
    n2 = w
    wid = w
    nbl = 0
  END IF
  IF (ALL(WID .EQ. 0)) n = 0
  SE%w = w
  CALL PrepareBox(title, SE, m, n, wid, widp, lin1, wleft, boxp)
  DO j = 1, n
    IF (SE%trm) THEN
      ! The substring n1:n2 already drops the common blanks,
      ! so no more characters are skipped (nblj = 0).
      CALL CopyToBox(x(:, j) (n1(j):n2(j)), lin1, wid(j), widp(j), &
                     0, boxp, wleft)
    ELSE
      IF (widp(j) .GT. LC) CALL CopySepToBox(REPEAT(' ', &
                                                    widp(j) - lc), &
                                             m, lin1, boxp, wleft)
      CALL CopyToBox(x(:, j), lin1, lc, lc, 0, boxp, wleft)
    END IF
    IF (J .LT. N) CALL CopySepToBox(SE%sep(1:SE%lsep), m, lin1, &
                                    boxp, wleft)
  END DO
  CALL FinishBox(title, SE, boxp)
END SUBROUTINE obj_DisplayMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DisplayString_Method

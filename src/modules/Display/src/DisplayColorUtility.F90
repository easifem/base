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
! date: 2026-12-13
! summary: Colors and styles for the output of DisplayValue
!
! This module decides whether `DisplayValue` writes ANSI colors on a unit, and
! holds the styles of the parts that `DisplayValue` colors.
!
! The color mode is a setting of `DisplaySettings_`:
!
! - `"ALWAYS"`: always color.
! - `"NEVER"`: never color.
! - `"AUTO"`: color only on `stdout` or `stderr` when it is a terminal.
!
! In the mode `"AUTO"` these environment variables are read:
!
! - `NO_COLOR` (not empty): no color.
! - `FORCE_COLOR` (not empty, not `0`): color, even if not a terminal.
! - `TERM=dumb`: no color.
!
! Numbers are colored by their text: negative, zero, or NaN and Inf.
!
! The escape codes come from the FACE module (`colorize`) of
! `src/modules/FACE`. They are added only when a
! line is written, so they never change the width of a column.

MODULE DisplayColorUtility
USE FACE, ONLY: colorize
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: ERROR_UNIT
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: OUTPUT_UNIT
IMPLICIT NONE
PRIVATE

PUBLIC :: DisplayColorStyle_
PUBLIC :: IsColorEnabled
PUBLIC :: ApplyColorStyle
PUBLIC :: IsColorMode
PUBLIC :: DISPCOLOR_TITLE
PUBLIC :: DISPCOLOR_RULE
PUBLIC :: DISPCOLOR_ELLIPSIS
PUBLIC :: DISPCOLOR_INFO
PUBLIC :: DISPCOLOR_NEGATIVE
PUBLIC :: DISPCOLOR_ZERO
PUBLIC :: DISPCOLOR_NONFINITE
PUBLIC :: GetEntryKind
PUBLIC :: GetEntryStyle
PUBLIC :: DISPCOLOR_CELL_PLAIN
PUBLIC :: DISPCOLOR_CELL_NEGATIVE
PUBLIC :: DISPCOLOR_CELL_ZERO
PUBLIC :: DISPCOLOR_CELL_NONFINITE

!----------------------------------------------------------------------------
!                                                         DisplayColorStyle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Foreground color, background color and style of a text
!
! Each field is a name known to FACE, for example `"CYAN_INTENSE"` or
! `"BOLD_ON"`. A color can also be a number of the 256-color palette,
! for example `"236"`. A blank field is not used.

TYPE DisplayColorStyle_
  CHARACTER(16) :: fg = ''
  !! foreground color
  CHARACTER(16) :: bg = ''
  !! background color
  CHARACTER(16) :: style = ''
  !! style, for example `"BOLD_ON"` or `"FAINT_ON"`
END TYPE DisplayColorStyle_

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_TITLE = &
                                       DisplayColorStyle_(fg="CYAN_INTENSE", &
                                                          style="BOLD_ON")
!! style of titles

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_RULE = &
                                       DisplayColorStyle_(fg="BLACK_INTENSE")
!! style of the underline and the padding of titles

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_ELLIPSIS = &
                                       DisplayColorStyle_(fg="YELLOW", &
                                                          style="FAINT_ON")
!! style of the dots that replace hidden entries

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_INFO = &
                                       DisplayColorStyle_(fg="BLACK_INTENSE")
!! style of the shape and type written after a title

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_NEGATIVE = &
                                       DisplayColorStyle_(fg="RED_INTENSE")
!! style of negative numbers

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_ZERO = &
                                       DisplayColorStyle_(fg="BLACK_INTENSE")
!! style of zeros

TYPE(DisplayColorStyle_), PARAMETER :: DISPCOLOR_NONFINITE = &
                                       DisplayColorStyle_(fg="WHITE_INTENSE", &
                                                          bg="RED", &
                                                          style="BOLD_ON")
!! style of NaN and Inf

CHARACTER(1), PARAMETER :: ESC = ACHAR(27)
!! escape character

INTEGER, PARAMETER :: DISPCOLOR_CELL_PLAIN = 0
!! a cell that gets no color
INTEGER, PARAMETER :: DISPCOLOR_CELL_NEGATIVE = 1
!! a negative number
INTEGER, PARAMETER :: DISPCOLOR_CELL_ZERO = 2
!! a zero
INTEGER, PARAMETER :: DISPCOLOR_CELL_NONFINITE = 3
!! NaN or Inf

#ifdef Windows_SYSTEM
INTERFACE
  FUNCTION c_isatty(fd) BIND(C, name="_isatty") RESULT(ans)
    IMPORT :: C_INT
    INTEGER(C_INT), VALUE :: fd
    INTEGER(C_INT) :: ans
  END FUNCTION c_isatty
END INTERFACE
#else
INTERFACE
  FUNCTION c_isatty(fd) BIND(C, name="isatty") RESULT(ans)
    IMPORT :: C_INT
    INTEGER(C_INT), VALUE :: fd
    INTEGER(C_INT) :: ans
  END FUNCTION c_isatty
END INTERFACE
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                IsColorMode
!----------------------------------------------------------------------------

! Returns true if `mode` is `"AUTO"`, `"ALWAYS"` or `"NEVER"`
! (upper case, blanks at the end are ignored).

PURE FUNCTION IsColorMode(mode) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: mode
  LOGICAL :: ans
  SELECT CASE (TRIM(mode))
  CASE ("AUTO", "ALWAYS", "NEVER")
    ans = .TRUE.
  CASE DEFAULT
    ans = .FALSE.
  END SELECT
END FUNCTION IsColorMode

!----------------------------------------------------------------------------
!                                                             IsColorEnabled
!----------------------------------------------------------------------------

! Returns true if `DisplayValue` colors its output on `unit` in the
! color `mode`.
! `mode` is upper case. The asterisk unit (-3) is taken as `stdout`.

FUNCTION IsColorEnabled(mode, unit) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: mode
  !! `"AUTO"`, `"ALWAYS"` or `"NEVER"`
  INTEGER, INTENT(IN) :: unit
  !! unit of the output
  LOGICAL :: ans
  INTEGER(C_INT) :: fd

  ans = .FALSE.
  SELECT CASE (TRIM(mode))
  CASE ("ALWAYS")
    ans = .TRUE.
    RETURN
  CASE ("AUTO")
  CASE DEFAULT
    RETURN
  END SELECT

  IF (unit .EQ. -3 .OR. unit .EQ. OUTPUT_UNIT) THEN
    fd = 1_C_INT
  ELSE IF (unit .EQ. ERROR_UNIT) THEN
    fd = 2_C_INT
  ELSE
    RETURN
  END IF

  ans = IsColorTerminal(fd)
END FUNCTION IsColorEnabled

!----------------------------------------------------------------------------
!                                                            IsColorTerminal
!----------------------------------------------------------------------------

! Returns true if the mode `"AUTO"` colors the file descriptor `fd`.
! It reads `NO_COLOR`, `FORCE_COLOR` and `TERM`, then asks the system
! whether `fd` is a terminal.

FUNCTION IsColorTerminal(fd) RESULT(ans)
  INTEGER(C_INT), INTENT(IN) :: fd
  !! file descriptor: 1 for `stdout`, 2 for `stderr`
  LOGICAL :: ans
  CHARACTER(16) :: val
  INTEGER :: n, STAT

  ans = .FALSE.
  CALL GET_ENVIRONMENT_VARIABLE("NO_COLOR", val, length=n, status=STAT)
  IF (STAT .NE. 1 .AND. n .GT. 0) RETURN

  CALL GET_ENVIRONMENT_VARIABLE("FORCE_COLOR", val, length=n, &
                                status=STAT)
  IF (STAT .NE. 1 .AND. n .GT. 0) THEN
    ans = TRIM(val) .NE. "0"
    RETURN
  END IF

  CALL GET_ENVIRONMENT_VARIABLE("TERM", val, length=n, status=STAT)
  IF (STAT .EQ. 0 .AND. TRIM(val) .EQ. "dumb") RETURN

  ans = c_isatty(fd) .NE. 0_C_INT
END FUNCTION IsColorTerminal

!----------------------------------------------------------------------------
!                                                            ApplyColorStyle
!----------------------------------------------------------------------------

! Returns `s` wrapped in the escape codes of `st`.
! A blank field of `st` adds no code.
! A color that is a number, for example `"236"`, is a color of the
! 256-color palette. Other colors and the style come from FACE.

FUNCTION ApplyColorStyle(s, st) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  TYPE(DisplayColorStyle_), INTENT(IN) :: st
  CHARACTER(:), ALLOCATABLE :: ans

  ans = s
  IF (LEN_TRIM(st%style) .GT. 0) ans = colorize(ans, &
                                                style=TRIM(st%style))
  IF (LEN_TRIM(st%bg) .GT. 0) THEN
    IF (IsPalette(st%bg)) THEN
      ans = PaletteCode("48", st%bg)//ans//ESC//"[0m"
    ELSE
      ans = colorize(ans, color_bg=TRIM(st%bg))
    END IF
  END IF
  IF (LEN_TRIM(st%fg) .GT. 0) THEN
    IF (IsPalette(st%fg)) THEN
      ans = PaletteCode("38", st%fg)//ans//ESC//"[0m"
    ELSE
      ans = colorize(ans, color_fg=TRIM(st%fg))
    END IF
  END IF
END FUNCTION ApplyColorStyle

!----------------------------------------------------------------------------
!                                                                  IsPalette
!----------------------------------------------------------------------------

! Returns true if the color `c` is a number of the 256-color palette.

PURE FUNCTION IsPalette(c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: c
  !! color, a FACE name or a number
  LOGICAL :: ans
  ans = LEN_TRIM(c) .GT. 0 .AND. VERIFY(TRIM(c), "0123456789") .EQ. 0
END FUNCTION IsPalette

!----------------------------------------------------------------------------
!                                                                PaletteCode
!----------------------------------------------------------------------------

! Returns the escape code that sets the palette color `c`.
! `layer` is `"38"` for the foreground and `"48"` for the background.

PURE FUNCTION PaletteCode(layer, c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: layer
  !! `"38"` or `"48"`
  CHARACTER(*), INTENT(IN) :: c
  !! number of the color, 0 to 255
  CHARACTER(:), ALLOCATABLE :: ans
  ans = ESC//"["//layer//";5;"//TRIM(c)//"m"
END FUNCTION PaletteCode

!----------------------------------------------------------------------------
!                                                               GetEntryKind
!----------------------------------------------------------------------------

! Returns the kind of the number written in `s`.
! The kind is one of the `DISPCOLOR_CELL_*` constants.
! A zero has only the digit 0 before its exponent.
! `zas` is the string that replaces zeros; it is a zero too.
! Text that is not a number is plain.

PURE FUNCTION GetEntryKind(s, zas) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  !! formatted cell
  CHARACTER(*), INTENT(IN) :: zas
  !! string written instead of zeros; may be empty
  INTEGER :: ans
  CHARACTER(LEN(s)) :: t
  INTEGER :: n

  ans = DISPCOLOR_CELL_PLAIN
  t = ADJUSTL(s)
  n = LEN_TRIM(t)
  IF (n .EQ. 0) RETURN

  IF (LEN_TRIM(zas) .GT. 0) THEN
    IF (t(1:n) .EQ. TRIM(ADJUSTL(zas))) THEN
      ans = DISPCOLOR_CELL_ZERO
      RETURN
    END IF
  END IF

  IF (INDEX(t(1:n), "NaN") .GT. 0 .OR. INDEX(t(1:n), "Inf") .GT. 0) THEN
    ans = DISPCOLOR_CELL_NONFINITE
    RETURN
  END IF

  ans = NumberKind(t(1:n))
END FUNCTION GetEntryKind

!----------------------------------------------------------------------------
!                                                                 NumberKind
!----------------------------------------------------------------------------

! Returns the kind of the finite number `t`, without blanks.
! Text that is not a number is plain.

PURE FUNCTION NumberKind(t) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: t
  !! formatted number, without blanks
  INTEGER :: ans
  INTEGER :: e

  ans = DISPCOLOR_CELL_PLAIN
  IF (VERIFY(t, "0123456789+-.EeDd") .NE. 0) RETURN
  IF (SCAN(t, "0123456789") .EQ. 0) RETURN

  e = SCAN(t, "EeDd")
  IF (e .EQ. 0) e = LEN(t) + 1
  IF (VERIFY(t(1:e - 1), "0+-.") .EQ. 0) THEN
    ans = DISPCOLOR_CELL_ZERO
  ELSE IF (t(1:1) .EQ. "-") THEN
    ans = DISPCOLOR_CELL_NEGATIVE
  END IF
END FUNCTION NumberKind

!----------------------------------------------------------------------------
!                                                              GetEntryStyle
!----------------------------------------------------------------------------

! Returns the color style of a cell of kind `cellkind`.

PURE FUNCTION GetEntryStyle(cellkind) RESULT(ans)
  INTEGER, INTENT(IN) :: cellkind
  !! one of the `DISPCOLOR_CELL_*` constants
  TYPE(DisplayColorStyle_) :: ans
  SELECT CASE (cellkind)
  CASE (DISPCOLOR_CELL_NEGATIVE)
    ans = DISPCOLOR_NEGATIVE
  CASE (DISPCOLOR_CELL_ZERO)
    ans = DISPCOLOR_ZERO
  CASE (DISPCOLOR_CELL_NONFINITE)
    ans = DISPCOLOR_NONFINITE
  CASE DEFAULT
    ans = DisplayColorStyle_()
  END SELECT
END FUNCTION GetEntryStyle

END MODULE DisplayColorUtility

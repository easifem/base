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
! summary: Colors and styles for the output of DISP
!
! This module decides whether `DISP` writes ANSI colors on a unit, and
! holds the styles of the parts that `DISP` colors.
!
! The color mode is a setting of `DISP_SETTINGS`:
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
! The escape codes come from FACE (`colorize`). They are added only when a
! line is written, so they never change the width of a column.

MODULE DISPCOLORMODULE
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: OUTPUT_UNIT, ERROR_UNIT
USE face, ONLY: colorize
IMPLICIT NONE
PRIVATE

PUBLIC :: dispcolor_style
PUBLIC :: dispcolor_enabled
PUBLIC :: dispcolor_apply
PUBLIC :: dispcolor_modeok
PUBLIC :: DISPCOLOR_TITLE
PUBLIC :: DISPCOLOR_RULE
PUBLIC :: DISPCOLOR_ELLIPSIS

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Foreground color, background color and style of a text
!
! Each field is a name known to FACE, for example `"CYAN_INTENSE"` or
! `"BOLD_ON"`, or a 24-bit color `"#rrggbb"`. A blank field is not used.

TYPE dispcolor_style
  CHARACTER(16) :: fg = ''
  !! foreground color
  CHARACTER(16) :: bg = ''
  !! background color
  CHARACTER(16) :: style = ''
  !! style, for example `"BOLD_ON"` or `"FAINT_ON"`
END TYPE dispcolor_style

TYPE(dispcolor_style), PARAMETER :: DISPCOLOR_TITLE = &
  dispcolor_style(fg="CYAN_INTENSE", style="BOLD_ON")
!! style of titles

TYPE(dispcolor_style), PARAMETER :: DISPCOLOR_RULE = &
  dispcolor_style(fg="BLACK_INTENSE")
!! style of the underline and the padding of titles

TYPE(dispcolor_style), PARAMETER :: DISPCOLOR_ELLIPSIS = &
  dispcolor_style(fg="YELLOW", style="FAINT_ON")
!! style of the dots that replace hidden entries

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
!                                                           dispcolor_modeok
!----------------------------------------------------------------------------

! Returns true if `mode` is `"AUTO"`, `"ALWAYS"` or `"NEVER"`
! (upper case, blanks at the end are ignored).

PURE FUNCTION dispcolor_modeok(mode) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: mode
  LOGICAL :: ans
  SELECT CASE (TRIM(mode))
  CASE ("AUTO", "ALWAYS", "NEVER")
    ans = .TRUE.
  CASE DEFAULT
    ans = .FALSE.
  END SELECT
END FUNCTION dispcolor_modeok

!----------------------------------------------------------------------------
!                                                          dispcolor_enabled
!----------------------------------------------------------------------------

! Returns true if `DISP` colors its output on `unit` in the color `mode`.
! `mode` is upper case. The asterisk unit (-3) is taken as `stdout`.

FUNCTION dispcolor_enabled(mode, unit) RESULT(ans)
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

  ans = dispcolor_autofd(fd)
END FUNCTION dispcolor_enabled

!----------------------------------------------------------------------------
!                                                           dispcolor_autofd
!----------------------------------------------------------------------------

! Returns true if the mode `"AUTO"` colors the file descriptor `fd`.
! It reads `NO_COLOR`, `FORCE_COLOR` and `TERM`, then asks the system
! whether `fd` is a terminal.

FUNCTION dispcolor_autofd(fd) RESULT(ans)
  INTEGER(C_INT), INTENT(IN) :: fd
  !! file descriptor: 1 for `stdout`, 2 for `stderr`
  LOGICAL :: ans
  CHARACTER(16) :: val
  INTEGER :: n, stat

  ans = .FALSE.
  CALL GET_ENVIRONMENT_VARIABLE("NO_COLOR", val, length=n, status=stat)
  IF (stat .NE. 1 .AND. n .GT. 0) RETURN

  CALL GET_ENVIRONMENT_VARIABLE("FORCE_COLOR", val, length=n, status=stat)
  IF (stat .NE. 1 .AND. n .GT. 0) THEN
    ans = TRIM(val) .NE. "0"
    RETURN
  END IF

  CALL GET_ENVIRONMENT_VARIABLE("TERM", val, length=n, status=stat)
  IF (stat .EQ. 0 .AND. TRIM(val) .EQ. "dumb") RETURN

  ans = c_isatty(fd) .NE. 0_C_INT
END FUNCTION dispcolor_autofd

!----------------------------------------------------------------------------
!                                                            dispcolor_apply
!----------------------------------------------------------------------------

! Returns `s` wrapped in the escape codes of `st`.
! A blank field of `st` adds no code.

FUNCTION dispcolor_apply(s, st) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  TYPE(dispcolor_style), INTENT(IN) :: st
  CHARACTER(:), ALLOCATABLE :: ans

  ans = s
  IF (LEN_TRIM(st%style) .GT. 0) ans = colorize(ans, style=TRIM(st%style))
  IF (LEN_TRIM(st%bg) .GT. 0) ans = colorize(ans, color_bg=TRIM(st%bg))
  IF (LEN_TRIM(st%fg) .GT. 0) ans = colorize(ans, color_fg=TRIM(st%fg))
END FUNCTION dispcolor_apply

END MODULE DISPCOLORMODULE

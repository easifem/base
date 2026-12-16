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
! This module decides whether `DisplayValue` writes ANSI colors on a unit.
! It also holds the styles of the parts that `DisplayValue` colors.
!
! The color mode is a setting of `DisplaySettings_`:
!
! - `"ALWAYS"`: always color.
! - `"NEVER"`: never color.
! - `"AUTO"`: color only on `stdout` or `stderr` when it is a terminal.
!   Any other unit gets no color.
!
! In the mode `"AUTO"` these environment variables are read, in this
! order. The first one that applies decides.
!
! - `NO_COLOR` (not empty): no color.
! - `FORCE_COLOR` (not empty, not `0`): color, even if not a terminal.
!   `FORCE_COLOR=0` gives no color.
! - `TERM=dumb`: no color.
!
! `DisplayValue` colors a number by its text. A negative number, a zero,
! and NaN or Inf each have their own style.
!
! The escape codes come from the FACE module (`colorize`) of
! `src/modules/FACE`. They are added only when a line is written, so
! they never change the width of a column.

MODULE DisplayColorUtility
USE FACE, ONLY: colorize
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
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
                                       DisplayColorStyle_( &
                                       fg="WHITE_INTENSE", &
                                       bg="RED", &
                                       style="BOLD_ON")
!! style of NaN and Inf

CHARACTER(1), PARAMETER :: ESC = ACHAR(27)
!! escape character

INTEGER(I4B), PARAMETER :: DISPCOLOR_CELL_PLAIN = 0
!! a cell that gets no color
INTEGER(I4B), PARAMETER :: DISPCOLOR_CELL_NEGATIVE = 1
!! a negative number
INTEGER(I4B), PARAMETER :: DISPCOLOR_CELL_ZERO = 2
!! a zero
INTEGER(I4B), PARAMETER :: DISPCOLOR_CELL_NONFINITE = 3
!! NaN or Inf

#ifdef Windows_SYSTEM
! Binding to `_isatty` of the C runtime on Windows.
! It tells whether a file descriptor is a terminal.

INTERFACE
  FUNCTION c_isatty(fd) BIND(C, name="_isatty") RESULT(ans)
    IMPORT :: C_INT
    INTEGER(C_INT), VALUE :: fd
    !! file descriptor: 1 for `stdout`, 2 for `stderr`
    INTEGER(C_INT) :: ans
    !! not zero if `fd` is a terminal, zero if not
  END FUNCTION c_isatty
END INTERFACE
#else
! Binding to `isatty` of the C library on other systems.
! It tells whether a file descriptor is a terminal.

INTERFACE
  FUNCTION c_isatty(fd) BIND(C, name="isatty") RESULT(ans)
    IMPORT :: C_INT
    INTEGER(C_INT), VALUE :: fd
    !! file descriptor: 1 for `stdout`, 2 for `stderr`
    INTEGER(C_INT) :: ans
    !! not zero if `fd` is a terminal, zero if not
  END FUNCTION c_isatty
END INTERFACE
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                IsColorMode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks whether a text is a valid color mode
!
! Returns true if `mode` is `"AUTO"`, `"ALWAYS"` or `"NEVER"`.
! The function skips blanks at the end of `mode`.
!
! @note
! The comparison is case sensitive. The caller must convert `mode` to
! upper case first.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if `mode` is a valid color mode
!
! See also: [[IsColorEnabled]]

PURE FUNCTION IsColorMode(mode) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: mode
  !! text to check, in upper case
  LOGICAL(LGT) :: ans
  !! true if `mode` is `"AUTO"`, `"ALWAYS"` or `"NEVER"`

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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks whether `DisplayValue` colors the output on a unit
!
! Returns true if `DisplayValue` colors its output on `unit` in the
! color mode `mode`.
!
! 1. In the mode `"ALWAYS"` the answer is true.
! 2. In the mode `"AUTO"`, only `stdout` and `stderr` can be colored.
!    The asterisk unit (-3) counts as `stdout`.
!    The answer then comes from [[IsColorTerminal]].
! 3. In every other case the answer is false.
!
! @note
! The comparison of `mode` is case sensitive. The caller must convert
! `mode` to upper case first.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if the output on `unit` is colored
!
! See also: [[IsColorMode]], [[IsColorTerminal]]

FUNCTION IsColorEnabled(mode, unit) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: mode
  !! color mode: `"AUTO"`, `"ALWAYS"` or `"NEVER"`
  INTEGER(I4B), INTENT(IN) :: unit
  !! unit of the output
  LOGICAL(LGT) :: ans
  !! true if the output on `unit` is colored
  INTEGER(C_INT) :: fd

  ans = .FALSE.

  SELECT CASE (TRIM(mode))
  CASE ("ALWAYS")
    ans = .TRUE.
    RETURN
  CASE ("AUTO")
    ! decided below, from the unit and the environment
  CASE DEFAULT
    RETURN
  END SELECT

  IF ((unit .EQ. -3) .OR. (unit .EQ. OUTPUT_UNIT)) THEN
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks whether the mode `"AUTO"` colors a file descriptor
!
! Returns true if the mode `"AUTO"` colors the file descriptor `fd`.
! The function takes these steps in order and stops at the first one
! that decides.
!
! 1. If `NO_COLOR` is not empty, the answer is false.
! 2. If `FORCE_COLOR` is not empty, the answer is true, unless its
!    text is `0`.
! 3. If `TERM` is `dumb`, the answer is false.
! 4. Otherwise the answer is true if `fd` is a terminal.
!
! @note
! The function reads only the first 16 characters of `FORCE_COLOR` and
! `TERM`.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if `fd` gets color
!
! See also: [[IsColorEnabled]]

FUNCTION IsColorTerminal(fd) RESULT(ans)
  INTEGER(C_INT), INTENT(IN) :: fd
  !! file descriptor: 1 for `stdout`, 2 for `stderr`
  LOGICAL(LGT) :: ans
  !! true if `fd` gets color
  CHARACTER(16) :: val
  INTEGER(I4B) :: n, STAT

  ans = .FALSE.

  CALL GET_ENVIRONMENT_VARIABLE("NO_COLOR", val, length=n, status=STAT)
  IF ((STAT .NE. 1) .AND. (n .GT. 0)) RETURN

  CALL GET_ENVIRONMENT_VARIABLE("FORCE_COLOR", val, length=n, &
                                status=STAT)
  IF ((STAT .NE. 1) .AND. (n .GT. 0)) THEN
    ans = (TRIM(val) .NE. "0")
    RETURN
  END IF

  CALL GET_ENVIRONMENT_VARIABLE("TERM", val, length=n, status=STAT)
  IF ((STAT .EQ. 0) .AND. (TRIM(val) .EQ. "dumb")) RETURN

  ans = (c_isatty(fd) .NE. 0_C_INT)
END FUNCTION IsColorTerminal

!----------------------------------------------------------------------------
!                                                            ApplyColorStyle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Wraps a text in the escape codes of a color style
!
! Returns `s` wrapped in the escape codes of `st`.
! A blank field of `st` adds no code.
! If all fields are blank, the result is `s`.
!
! A color that is a number, for example `"236"`, is a color of the
! 256-color palette. Other colors and the style are names known to FACE.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - `s` with the escape codes
!
! See also: [[DisplayColorStyle_]], [[IsPalette]], [[PaletteCode]]

FUNCTION ApplyColorStyle(s, st) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  !! text to color
  TYPE(DisplayColorStyle_), INTENT(IN) :: st
  !! foreground color, background color and style
  CHARACTER(:), ALLOCATABLE :: ans
  !! `s` wrapped in the escape codes of `st`

  ans = s

  IF (LEN_TRIM(st%style) .GT. 0) THEN
    ans = colorize(ans, style=TRIM(st%style))
  END IF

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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks whether a color is a number of the 256-color palette
!
! Returns true if `c` is not blank and holds only digits.
! The function skips blanks at the end of `c`.
! It does not check that the number is in the range 0 to 255.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `c` is a palette number
!
! See also: [[PaletteCode]], [[ApplyColorStyle]]

PURE FUNCTION IsPalette(c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: c
  !! color, a FACE name or a number
  LOGICAL(LGT) :: ans
  !! true if `c` is a palette number

  ans = (LEN_TRIM(c) .GT. 0) .AND. &
        (VERIFY(TRIM(c), "0123456789") .EQ. 0)
END FUNCTION IsPalette

!----------------------------------------------------------------------------
!                                                                PaletteCode
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the escape code of a color of the 256-color palette
!
! Returns the escape code that sets the palette color `c`.
! `layer` is `"38"` for the foreground and `"48"` for the background.
! The function does not check `layer` or `c`.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the escape code
!
! See also: [[IsPalette]], [[ApplyColorStyle]]

PURE FUNCTION PaletteCode(layer, c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: layer
  !! `"38"` or `"48"`
  CHARACTER(*), INTENT(IN) :: c
  !! number of the color, 0 to 255
  CHARACTER(:), ALLOCATABLE :: ans
  !! escape code that sets the color `c` on `layer`

  ans = ESC//"["//layer//";5;"//TRIM(c)//"m"
END FUNCTION PaletteCode

!----------------------------------------------------------------------------
!                                                               GetEntryKind
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the kind of the number written in a formatted cell
!
! Returns the kind of the number written in `s`.
! The kind is one of the `DISPCOLOR_CELL_*` constants.
! The function skips blanks at both ends of `s`.
!
! 1. A blank `s` is plain.
! 2. If `s` equals `zas`, it is a zero.
! 3. If `s` contains `NaN` or `Inf`, it is `DISPCOLOR_CELL_NONFINITE`.
! 4. Otherwise [[NumberKind]] decides.
!
! Text that is not a number is plain.
!
! Returns:
!   ans : INTEGER(I4B) - one of the `DISPCOLOR_CELL_*` constants
!
! See also: [[NumberKind]], [[GetEntryStyle]]

PURE FUNCTION GetEntryKind(s, zas) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  !! formatted cell
  CHARACTER(*), INTENT(IN) :: zas
  !! string written instead of zeros; may be empty
  INTEGER(I4B) :: ans
  !! kind of the cell, one of the `DISPCOLOR_CELL_*` constants
  CHARACTER(LEN(s)) :: t
  INTEGER(I4B) :: n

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

  IF ((INDEX(t(1:n), "NaN") .GT. 0) .OR. &
      (INDEX(t(1:n), "Inf") .GT. 0)) THEN
    ans = DISPCOLOR_CELL_NONFINITE
    RETURN
  END IF

  ans = NumberKind(t(1:n))
END FUNCTION GetEntryKind

!----------------------------------------------------------------------------
!                                                                 NumberKind
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the kind of a finite number written as text
!
! Returns the kind of the finite number `t`, without blanks.
! The kind is one of the `DISPCOLOR_CELL_*` constants.
!
! 1. Text with other characters than digits, signs, a point and an
!    exponent letter (`E`, `e`, `D`, `d`) is plain.
! 2. Text without a digit is plain.
! 3. If the part before the exponent has only the digit 0, signs and
!    points, the number is a zero. For example, `-0.00` is a zero.
! 4. If the text starts with `-`, the number is negative.
! 5. Any other text is plain.
!
! Returns:
!   ans : INTEGER(I4B) - one of the `DISPCOLOR_CELL_*` constants
!
! See also: [[GetEntryKind]]

PURE FUNCTION NumberKind(t) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: t
  !! formatted number, without blanks
  INTEGER(I4B) :: ans
  !! kind of the number, one of the `DISPCOLOR_CELL_*` constants
  INTEGER(I4B) :: e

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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the color style of a cell kind
!
! Returns the color style of a cell of kind `cellkind`.
! A negative number, a zero, and NaN or Inf get `DISPCOLOR_NEGATIVE`,
! `DISPCOLOR_ZERO` and `DISPCOLOR_NONFINITE`.
! Any other value of `cellkind` gets a style with blank fields, which
! adds no color.
!
! Returns:
!   ans : TYPE(DisplayColorStyle_) - style of the cell
!
! See also: [[GetEntryKind]], [[ApplyColorStyle]]

PURE FUNCTION GetEntryStyle(cellkind) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: cellkind
  !! one of the `DISPCOLOR_CELL_*` constants
  TYPE(DisplayColorStyle_) :: ans
  !! style of the cell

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

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DisplayColorUtility

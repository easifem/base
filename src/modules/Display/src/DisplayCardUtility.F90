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
! summary: Parts of the card layout of `Display`
!
! On a terminal with colors, `Display` writes a vector or a matrix as a
! card:
!
! - a header line, with a pill that holds the name, the shape and the
!   type, and a note such as `showing 8 of 10 rows`;
! - a box with rounded corners around the entries;
! - every second row of entries on a grey band;
! - a line of chips with a summary, such as the minimum and maximum.
!
! This module builds the header line and the chips, and holds the
! Unicode characters and the colors of the card.
! `DisplayBoxUtility` writes the box.
!
! The ends of the pill, the chips and the bands are square by default.
! With the shape `"ROUND"`, they are half circles. These are the
! characters U+E0B6 and U+E0B4. Nerd Fonts have these characters.
!
! Colors are numbers of the 256-color palette. Each text on a colored
! background has its own foreground color. This keeps the text legible
! on dark and on light terminals.

MODULE DisplayCardUtility
USE DisplayColorUtility, ONLY: ApplyColorStyle
USE DisplayColorUtility, ONLY: DisplayColorStyle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: GetCardHeader
PUBLIC :: GetCardChip
PUBLIC :: GetCardCap
PUBLIC :: IsCardRound
PUBLIC :: IsCardShape
PUBLIC :: GetTextWidth
PUBLIC :: CARD_BORDER
PUBLIC :: CARD_RULE
PUBLIC :: CARD_ZEBRA
PUBLIC :: CARD_ZEBRA_BG
PUBLIC :: CARD_COLNUM
PUBLIC :: CARD_ROWNUM
PUBLIC :: CARD_CHIP_PLAIN
PUBLIC :: CARD_CHIP_HIGH
PUBLIC :: CARD_CHIP_GOOD
PUBLIC :: CARD_CHIP_BAD
PUBLIC :: UTF8_ELLIPSIS
PUBLIC :: UTF8_VDOTS
PUBLIC :: UTF8_DDOTS
PUBLIC :: UTF8_HLINE
PUBLIC :: UTF8_VLINE
PUBLIC :: UTF8_DASH
PUBLIC :: UTF8_TL
PUBLIC :: UTF8_TR
PUBLIC :: UTF8_BL
PUBLIC :: UTF8_BR
PUBLIC :: UTF8_TIMES
PUBLIC :: UTF8_NORM2

CHARACTER(*), PARAMETER :: UTF8_ELLIPSIS = &
                           CHAR(226)//CHAR(128)//CHAR(166)
!! horizontal ellipsis U+2026
CHARACTER(*), PARAMETER :: UTF8_VDOTS = CHAR(226)//CHAR(139)//CHAR(174)
!! vertical ellipsis U+22EE
CHARACTER(*), PARAMETER :: UTF8_DDOTS = CHAR(226)//CHAR(139)//CHAR(177)
!! down right diagonal ellipsis U+22F1
CHARACTER(*), PARAMETER :: UTF8_HLINE = CHAR(226)//CHAR(148)//CHAR(128)
!! box drawing light horizontal U+2500
CHARACTER(*), PARAMETER :: UTF8_VLINE = CHAR(226)//CHAR(148)//CHAR(130)
!! box drawing light vertical U+2502
CHARACTER(*), PARAMETER :: UTF8_DASH = CHAR(226)//CHAR(148)//CHAR(132)
!! box drawing light quadruple dash horizontal U+2504
CHARACTER(*), PARAMETER :: UTF8_TL = CHAR(226)//CHAR(149)//CHAR(173)
!! rounded corner, top left U+256D
CHARACTER(*), PARAMETER :: UTF8_TR = CHAR(226)//CHAR(149)//CHAR(174)
!! rounded corner, top right U+256E
CHARACTER(*), PARAMETER :: UTF8_BL = CHAR(226)//CHAR(149)//CHAR(176)
!! rounded corner, bottom left U+2570
CHARACTER(*), PARAMETER :: UTF8_BR = CHAR(226)//CHAR(149)//CHAR(175)
!! rounded corner, bottom right U+256F
CHARACTER(*), PARAMETER :: UTF8_TIMES = CHAR(195)//CHAR(151)
!! multiplication sign U+00D7
CHARACTER(*), PARAMETER :: UTF8_NORM2 = &
                           CHAR(226)//CHAR(128)//CHAR(150)//CHAR(194)// &
                           CHAR(183)//CHAR(226)//CHAR(128)//CHAR(150)// &
                           CHAR(226)//CHAR(130)//CHAR(130)
!! the label of the 2-norm, a double bar, a dot, a double bar and a 2
CHARACTER(*), PARAMETER :: CAP_LEFT = CHAR(238)//CHAR(130)//CHAR(182)
!! left half circle U+E0B6 of the Nerd Fonts
CHARACTER(*), PARAMETER :: CAP_RIGHT = CHAR(238)//CHAR(130)//CHAR(180)
!! right half circle U+E0B4 of the Nerd Fonts

CHARACTER(*), PARAMETER :: NAME_BG = "75"
!! background of the name in the header
CHARACTER(*), PARAMETER :: CHIP_BG = "237"
!! background of the chips and of the pill in the header
CHARACTER(*), PARAMETER :: CARD_ZEBRA_BG = "235"
!! background of every second row of entries

TYPE(DisplayColorStyle_), PARAMETER :: CARD_BORDER = &
                                       DisplayColorStyle_(fg="240")
!! style of the box
TYPE(DisplayColorStyle_), PARAMETER :: CARD_RULE = &
                                       DisplayColorStyle_(fg="238")
!! style of the dashed rules in the box
TYPE(DisplayColorStyle_), PARAMETER :: CARD_ZEBRA = &
                                       DisplayColorStyle_(fg="252", &
                                                          bg=CARD_ZEBRA_BG)
!! style of every second row of entries
TYPE(DisplayColorStyle_), PARAMETER :: CARD_COLNUM = &
                                       DisplayColorStyle_(fg="244", &
                                                          style="BOLD_ON")
!! style of the column numbers
TYPE(DisplayColorStyle_), PARAMETER :: CARD_ROWNUM = &
                                       DisplayColorStyle_(fg="242")
!! style of the row numbers
TYPE(DisplayColorStyle_), PARAMETER :: NAME_ST = &
                                       DisplayColorStyle_(fg="234", &
                                                          bg=NAME_BG, &
                                                          style="BOLD_ON")
!! style of the name in the header
TYPE(DisplayColorStyle_), PARAMETER :: SHAPE_ST = &
                                       DisplayColorStyle_(fg="252", &
                                                          bg=CHIP_BG)
!! style of the shape in the header
TYPE(DisplayColorStyle_), PARAMETER :: SEP_ST = &
                                       DisplayColorStyle_(fg="243", &
                                                          bg=CHIP_BG)
!! style of the separator in the header
TYPE(DisplayColorStyle_), PARAMETER :: KIND_ST = &
                                       DisplayColorStyle_(fg="176", &
                                                          bg=CHIP_BG)
!! style of the type in the header
TYPE(DisplayColorStyle_), PARAMETER :: NOTE_ST = DisplayColorStyle_(fg="243")
!! style of the note after the pill
TYPE(DisplayColorStyle_), PARAMETER :: LABEL_ST = &
                                       DisplayColorStyle_(fg="245", &
                                                          bg=CHIP_BG)
!! style of the label of a chip

INTEGER(I4B), PARAMETER :: CARD_CHIP_PLAIN = 0
!! a chip with a plain value
INTEGER(I4B), PARAMETER :: CARD_CHIP_HIGH = 1
!! a chip with a highlighted value, such as the minimum
INTEGER(I4B), PARAMETER :: CARD_CHIP_GOOD = 2
!! a chip with a good value, such as no NaN
INTEGER(I4B), PARAMETER :: CARD_CHIP_BAD = 3
!! a chip with a bad value, such as some NaN

CONTAINS

!----------------------------------------------------------------------------
!                                                                IsCardShape
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Checks whether a text is a valid card shape
!
! Returns true if `shape` is `"AUTO"`, `"ROUND"` or `"SQUARE"`.
! The function skips blanks at the end of `shape`.
!
! @note
! The comparison is case sensitive. The caller must convert `shape` to
! upper case first.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if `shape` is a valid card shape
!
! See also: [[IsCardRound]]

PURE FUNCTION IsCardShape(shape) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: shape
  !! text to check, in upper case
  LOGICAL(LGT) :: ans
  !! true if `shape` is `"AUTO"`, `"ROUND"` or `"SQUARE"`

  SELECT CASE (TRIM(shape))
  CASE ("AUTO", "ROUND", "SQUARE")
    ans = .TRUE.
  CASE DEFAULT
    ans = .FALSE.
  END SELECT
END FUNCTION IsCardShape

!----------------------------------------------------------------------------
!                                                                IsCardRound
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Tells whether the ends of the card parts are round
!
! Returns true if the ends of the pill, the chips and the bands are
! round.
!
! - `"ROUND"` gives true.
! - `"SQUARE"` gives false.
! - `"AUTO"` reads the environment variable `EASIFEM_DISPLAY_ROUND`.
!   It gives true if the variable holds a value other than `0`.
!   If the variable is unset, empty or `0`, it gives false.
!
! Any other text gives false.
!
! @note
! The comparison is case sensitive. The caller must convert `shape` to
! upper case first.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if the ends are round
!
! See also: [[IsCardShape]], [[GetCardCap]]

FUNCTION IsCardRound(shape) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: shape
  !! `"AUTO"`, `"ROUND"` or `"SQUARE"`, upper case
  LOGICAL(LGT) :: ans
  !! true if the ends are round
  CHARACTER(8) :: val
  INTEGER(I4B) :: n, STAT

  SELECT CASE (TRIM(shape))
  CASE ("ROUND")
    ans = .TRUE.
  CASE ("AUTO")
    CALL GET_ENVIRONMENT_VARIABLE("EASIFEM_DISPLAY_ROUND", val, &
                                  length=n, status=STAT)
    ans = (STAT .NE. 1) .AND. (n .GT. 0) .AND. (TRIM(val) .NE. "0")
  CASE DEFAULT
    ans = .FALSE.
  END SELECT
END FUNCTION IsCardRound

!----------------------------------------------------------------------------
!                                                                 GetCardCap
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the left or right end of a colored part
!
! Returns the end of a colored part. The end is one column wide and
! has escape codes.
!
! - A round end is a half circle in the color `bg`.
! - A square end is a blank on the background `bg`.
!
! @note
! Every `side` other than `"L"` gives the right end. A square end is
! the same on both sides.
! @endnote
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the end, with escape codes
!
! See also: [[GetCardHeader]], [[GetCardChip]], [[IsCardRound]]

FUNCTION GetCardCap(side, bg, round) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: side
  !! `"L"` for the left end, `"R"` for the right end
  CHARACTER(*), INTENT(IN) :: bg
  !! background of the part, a number of the 256-color palette
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for a round end
  CHARACTER(:), ALLOCATABLE :: ans
  !! the end, with escape codes

  IF (.NOT. round) THEN
    ans = ApplyColorStyle(" ", DisplayColorStyle_(bg=bg))
  ELSE IF (side .EQ. "L") THEN
    ans = ApplyColorStyle(CAP_LEFT, DisplayColorStyle_(fg=bg))
  ELSE
    ans = ApplyColorStyle(CAP_RIGHT, DisplayColorStyle_(fg=bg))
  END IF
END FUNCTION GetCardCap

!----------------------------------------------------------------------------
!                                                              GetCardHeader
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the header line of a card
!
! Returns the header line of a card, with escape codes.
! The pill holds the name, the shape and the type. A thin bar
! separates the shape from the type.
! The note follows the pill.
!
! If `name` is empty, the pill has no name. If `note` is empty, the
! header has no note.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the header line
!
! See also: [[GetCardCap]], [[GetCardChip]]

FUNCTION GetCardHeader(name, shape, kind, note, round) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the value, for example `"a"`
  CHARACTER(*), INTENT(IN) :: shape
  !! shape, for example `"10x12"` or `"30-element"`
  CHARACTER(*), INTENT(IN) :: kind
  !! type, for example `"Matrix{Real64}"`
  CHARACTER(*), INTENT(IN) :: note
  !! text after the pill, for example `"showing 8 of 30"`
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! the header line, with escape codes

  IF (LEN_TRIM(name) .GT. 0) THEN
    ans = GetCardCap("L", NAME_BG, round)// &
          ApplyColorStyle(TRIM(name)//" ", NAME_ST)// &
          ApplyColorStyle(" "//shape, SHAPE_ST)
  ELSE
    ans = GetCardCap("L", CHIP_BG, round)// &
          ApplyColorStyle(shape, SHAPE_ST)
  END IF

  ans = ans//ApplyColorStyle(" "//UTF8_VLINE//" ", SEP_ST)// &
        ApplyColorStyle(kind, KIND_ST)//GetCardCap("R", CHIP_BG, round)

  IF (LEN_TRIM(note) .GT. 0) THEN
    ans = ans//"   "//ApplyColorStyle(note, NOTE_ST)
  END IF
END FUNCTION GetCardHeader

!----------------------------------------------------------------------------
!                                                                GetCardChip
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns a chip with a label and a value
!
! Returns a chip, with escape codes. A chip shows a label and a value
! on a dark background, for example the minimum of the entries.
!
! The argument `vkind` sets the color of the value. It is one of
! `CARD_CHIP_PLAIN`, `CARD_CHIP_HIGH`, `CARD_CHIP_GOOD` and
! `CARD_CHIP_BAD`. Any other number gives the plain color.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the chip
!
! See also: [[GetCardCap]], [[GetCardHeader]]

FUNCTION GetCardChip(label, VALUE, vkind, round) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: label
  !! label, for example `"min"`
  CHARACTER(*), INTENT(IN) :: VALUE
  !! value as text
  INTEGER(I4B), INTENT(IN) :: vkind
  !! kind of the value, one of the `CARD_CHIP_*` constants
  LOGICAL(LGT), INTENT(IN) :: round
  !! true for round ends
  CHARACTER(:), ALLOCATABLE :: ans
  !! the chip, with escape codes
  TYPE(DisplayColorStyle_) :: st

  SELECT CASE (vkind)
  CASE (CARD_CHIP_HIGH)
    st = DisplayColorStyle_(fg="179", bg=CHIP_BG, style="BOLD_ON")
  CASE (CARD_CHIP_GOOD)
    st = DisplayColorStyle_(fg="114", bg=CHIP_BG)
  CASE (CARD_CHIP_BAD)
    st = DisplayColorStyle_(fg="204", bg=CHIP_BG, style="BOLD_ON")
  CASE DEFAULT
    st = SHAPE_ST
  END SELECT

  ans = GetCardCap("L", CHIP_BG, round)// &
        ApplyColorStyle(label//" ", LABEL_ST)// &
        ApplyColorStyle(VALUE, st)//GetCardCap("R", CHIP_BG, round)
END FUNCTION GetCardChip

!----------------------------------------------------------------------------
!                                                               GetTextWidth
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the number of terminal columns that a text fills
!
! Returns the number of terminal columns that `s` fills.
! Escape codes fill no column. Each UTF-8 character fills one column.
!
! @warning
! The result is wrong for characters that fill two columns, such as
! some Asian characters and emoji.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - number of columns
!
! See also: [[GetCardHeader]], [[GetCardChip]]

PURE FUNCTION GetTextWidth(s) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  !! text with escape codes and UTF-8 characters
  INTEGER(I4B) :: ans
  !! number of terminal columns that `s` fills
  INTEGER(I4B) :: i, c
  LOGICAL(LGT) :: incode

  ans = 0
  incode = .FALSE.

  DO i = 1, LEN(s)
    c = ICHAR(s(i:i))
    IF (incode) THEN
      ! A letter ends the escape code; the "[" belongs to its start
      incode = .NOT. ((c .GE. 64) .AND. (c .LE. 126) &
                      .AND. (s(i:i) .NE. "["))
    ELSE IF (c .EQ. 27) THEN
      incode = .TRUE.
    ELSE IF (IAND(c, 192) .NE. 128) THEN
      ans = ans + 1
    END IF
  END DO
END FUNCTION GetTextWidth

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DisplayCardUtility

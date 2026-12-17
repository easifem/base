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
! date: 2026-12-17
! summary: Tables with named columns for the `Display` methods of data types
!
! A table has one name per column and one number or text per cell.
! On a terminal with colors it is a box in the style of a card.
! Elsewhere it is plain text.
!
! The caller decides once, with `UseCard`, and passes the answer as
! `iscard` to every routine of this module.

MODULE DisplayTableUtility
USE Display_Method, ONLY: CardName
USE Display_Method, ONLY: CardRound
USE Display_Method, ONLY: Display
USE DisplayCardUtility, ONLY: CARD_BORDER
USE DisplayCardUtility, ONLY: CARD_COLNUM
USE DisplayCardUtility, ONLY: CARD_ROWNUM
USE DisplayCardUtility, ONLY: CARD_ZEBRA
USE DisplayCardUtility, ONLY: CARD_ZEBRA_BG
USE DisplayCardUtility, ONLY: GetCardHeader
USE DisplayCardUtility, ONLY: UTF8_BL
USE DisplayCardUtility, ONLY: UTF8_BR
USE DisplayCardUtility, ONLY: UTF8_HLINE
USE DisplayCardUtility, ONLY: UTF8_TL
USE DisplayCardUtility, ONLY: UTF8_TR
USE DisplayCardUtility, ONLY: UTF8_VDOTS
USE DisplayCardUtility, ONLY: UTF8_VLINE
USE DisplayColorUtility, ONLY: ApplyColorStyle
USE DisplayColorUtility, ONLY: DISPCOLOR_ELLIPSIS
USE DisplayColorUtility, ONLY: DisplayColorStyle_
USE DisplayColorUtility, ONLY: GetEntryKind
USE DisplayColorUtility, ONLY: GetEntryStyle
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
IMPLICIT NONE
PRIVATE

PUBLIC :: DISPTABLE_LEN
PUBLIC :: DisplayTable
PUBLIC :: DisplayTableHeader
PUBLIC :: DisplayTableLine
PUBLIC :: FormatReal
PUBLIC :: GetRealFormat
PUBLIC :: GetShownRows
PUBLIC :: PadLeft

INTEGER(I4B), PARAMETER :: DISPTABLE_LEN = 32
!! number of characters of a cell

INTEGER(I4B), PARAMETER :: MIN_ROW = 4
!! number of rows shown at each end of a shortened table

CHARACTER(*), PARAMETER :: UTF8_TDOWN = CHAR(226)//CHAR(148)//CHAR(172)
!! box drawing light down and horizontal U+252C
CHARACTER(*), PARAMETER :: UTF8_TUP = CHAR(226)//CHAR(148)//CHAR(180)
!! box drawing light up and horizontal U+2534
CHARACTER(*), PARAMETER :: UTF8_TRIGHT = CHAR(226)//CHAR(148)//CHAR(156)
!! box drawing light vertical and right U+251C
CHARACTER(*), PARAMETER :: UTF8_TLEFT = CHAR(226)//CHAR(148)//CHAR(164)
!! box drawing light vertical and left U+2524
CHARACTER(*), PARAMETER :: UTF8_CROSS = CHAR(226)//CHAR(148)//CHAR(188)
!! box drawing light vertical and horizontal U+253C

CONTAINS

!----------------------------------------------------------------------------
!                                                               GetShownRows
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Selects the rows that a table shows
!
! If `full` is true, or if there are at most 8 rows, it selects every row
! and sets `cut` to 0. Otherwise it selects the first 4 and the last 4
! rows. Then `cut` is 4, the number of rows before the hidden ones.

PURE SUBROUTINE GetShownRows(n, full, ids, cut)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of rows
  LOGICAL(LGT), INTENT(IN) :: full
  !! if true, selects every row
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: ids(:)
  !! numbers of the rows to show
  INTEGER(I4B), INTENT(OUT) :: cut
  !! number of rows before the hidden rows, 0 if no row is hidden
  INTEGER(I4B) :: ii

  IF (full .OR. (n .LE. 2 * MIN_ROW)) THEN
    ids = [(ii, ii=1, n)]
    cut = 0
  ELSE
    ids = [(ii, ii=1, MIN_ROW), (ii, ii=n - MIN_ROW + 1, n)]
    cut = MIN_ROW
  END IF
END SUBROUTINE GetShownRows

!----------------------------------------------------------------------------
!                                                              GetRealFormat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Returns the format for the numbers of a column
!
! Returns the format of a column: six decimals, or scientific notation if
! the largest finite absolute value is too small or too large for it.

PURE FUNCTION GetRealFormat(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! entries of the column
  CHARACTER(8) :: ans
  !! format, with the width `DISPTABLE_LEN`
  REAL(DFP) :: xmax
  INTEGER(I4B) :: ii

  xmax = 0.0_DFP
  DO ii = 1, SIZE(x)
    IF (IEEE_IS_FINITE(x(ii))) xmax = MAX(xmax, ABS(x(ii)))
  END DO

  ans = "(F32.6)"
  IF (xmax .GE. 1.0E+6_DFP) ans = "(ES32.6)"
  IF ((xmax .GT. 0.0_DFP) .AND. (xmax .LT. 1.0E-3_DFP)) ans = "(ES32.6)"
END FUNCTION GetRealFormat

!----------------------------------------------------------------------------
!                                                                 FormatReal
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Formats a number for a table
!
! Returns `x` as left-adjusted text. A zero has no minus sign.

FUNCTION FormatReal(x, fmt) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  !! number
  CHARACTER(*), INTENT(IN) :: fmt
  !! format from `GetRealFormat`
  CHARACTER(DISPTABLE_LEN) :: ans
  !! text of the number

  WRITE (ans, fmt) x
  ans = ADJUSTL(ans)
  IF (VERIFY(TRIM(ans), "-0.") .EQ. 0) THEN
    IF (ans(1:1) .EQ. "-") ans = ans(2:)
  END IF
END FUNCTION FormatReal

!----------------------------------------------------------------------------
!                                                                    PadLeft
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Right-adjusts a text
!
! Returns `s` without blanks at its end, right-adjusted to the width `n`.

PURE FUNCTION PadLeft(s, n) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: s
  !! text
  INTEGER(I4B), INTENT(IN) :: n
  !! width
  CHARACTER(:), ALLOCATABLE :: ans
  !! text with blanks on its left

  ans = REPEAT(" ", MAX(0, n - LEN_TRIM(s)))//TRIM(s)
END FUNCTION PadLeft

!----------------------------------------------------------------------------
!                                                           DisplayTableLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Writes one line of a card or of a plain table
!
! In a card, no item waits on the unit, so the line goes straight to it.
! Plain text goes through `Display`, which first finishes a line that
! started with `advance="NO"`.

SUBROUTINE DisplayTableLine(aline, unitno, iscard)
  CHARACTER(*), INTENT(IN) :: aline
  !! text of the line
  INTEGER(I4B), INTENT(IN) :: unitno
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card

  IF (iscard) THEN
    WRITE (unitno, "(A)") aline
  ELSE
    CALL Display(aline, unitno=unitno, advance=.TRUE.)
  END IF
END SUBROUTINE DisplayTableLine

!----------------------------------------------------------------------------
!                                                         DisplayTableHeader
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Writes the title line of a card or of a plain table
!
! A card gets a pill with the name, `shape` and `kind`.
! Plain text gets `msg  (shape, kind)`.
! The text `note` follows, if it is not empty.

SUBROUTINE DisplayTableHeader(msg, shape, kind, note, unitno, iscard)
  CHARACTER(*), INTENT(IN) :: msg
  !! title given by the caller
  CHARACTER(*), INTENT(IN) :: shape
  !! first part of the description, for example `"4 points"`
  CHARACTER(*), INTENT(IN) :: kind
  !! second part of the description, for example `"2D"`
  CHARACTER(*), INTENT(IN) :: note
  !! text after the description, may be empty
  INTEGER(I4B), INTENT(IN) :: unitno
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(:), ALLOCATABLE :: aline

  IF (iscard) THEN
    aline = GetCardHeader(CardName(msg), shape, kind, note, CardRound())
  ELSE
    aline = "("//shape//", "//kind//")"
    IF (LEN_TRIM(msg) .GT. 0) aline = TRIM(msg)//"  "//aline
    IF (LEN_TRIM(note) .GT. 0) aline = aline//"  "//note
  END IF
  CALL DisplayTableLine(aline, unitno, iscard)
END SUBROUTINE DisplayTableHeader

!----------------------------------------------------------------------------
!                                                               DisplayTable
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Writes a table with named columns
!
! Writes the names of the columns, then the rows of `cells`.
! All texts are right-adjusted. Each column is as wide as its longest
! text.
!
! In a card, negative numbers are red, zeros are grey, and every second
! row has a grey background.

SUBROUTINE DisplayTable(head, cells, unitno, iscard, nid, cuts, rules, &
                        minWidth)
  CHARACTER(*), INTENT(IN) :: head(:)
  !! names of the columns
  CHARACTER(*), INTENT(IN) :: cells(:, :)
  !! text of the cells, indexed as (column, row)
  INTEGER(I4B), INTENT(IN) :: unitno
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  INTEGER(I4B), INTENT(IN) :: nid
  !! number of columns at the left that hold row numbers
  INTEGER(I4B), INTENT(IN) :: cuts(:)
  !! a row of dots follows each of these rows; 0 has no effect
  INTEGER(I4B), INTENT(IN) :: rules(:)
  !! a horizontal line follows each of these rows; 0 has no effect
  INTEGER(I4B), INTENT(IN) :: minWidth
  !! least width of the columns after the first `nid`
  INTEGER(I4B) :: widths(SIZE(head)), irow, jj
  CHARACTER(:), ALLOCATABLE :: top, mid, bottom

  DO jj = 1, SIZE(head)
    widths(jj) = LEN_TRIM(head(jj))
    DO irow = 1, SIZE(cells, 2)
      widths(jj) = MAX(widths(jj), LEN_TRIM(cells(jj, irow)))
    END DO
    IF (jj .GT. nid) widths(jj) = MAX(widths(jj), minWidth)
  END DO

  IF (iscard) THEN
    top = CardRule(UTF8_TL, UTF8_TDOWN, UTF8_TR, widths)
    mid = CardRule(UTF8_TRIGHT, UTF8_CROSS, UTF8_TLEFT, widths)
    bottom = CardRule(UTF8_BL, UTF8_TUP, UTF8_BR, widths)
    CALL DisplayTableLine(top, unitno, iscard)
    CALL DisplayTableLine(CardHeadRow(head, widths), unitno, iscard)
  ELSE
    mid = REPEAT("-", SUM(widths) + 2 * SIZE(widths))
    bottom = mid
    CALL DisplayTableLine(PlainRow(head, widths), unitno, iscard)
  END IF
  CALL DisplayTableLine(mid, unitno, iscard)

  DO irow = 1, SIZE(cells, 2)
    IF (iscard) THEN
      CALL DisplayTableLine(CardRow(cells(:, irow), widths, nid, &
                                    MOD(irow, 2_I4B) .EQ. 0), &
                            unitno, iscard)
    ELSE
      CALL DisplayTableLine(PlainRow(cells(:, irow), widths), &
                            unitno, iscard)
    END IF

    IF (ANY(cuts .EQ. irow)) THEN
      CALL DisplayTableLine(DotsRow(widths, iscard), unitno, iscard)
    END IF
    IF (ANY(rules .EQ. irow)) CALL DisplayTableLine(mid, unitno, iscard)
  END DO

  CALL DisplayTableLine(bottom, unitno, iscard)
END SUBROUTINE DisplayTable

!----------------------------------------------------------------------------
!                                                                   PlainRow
!----------------------------------------------------------------------------

! Returns one row of a plain table.

PURE FUNCTION PlainRow(cells, widths) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: cells(:)
  !! text of the columns
  INTEGER(I4B), INTENT(IN) :: widths(:)
  !! widths of the columns
  CHARACTER(:), ALLOCATABLE :: ans
  !! row
  INTEGER(I4B) :: jj

  ans = ""
  DO jj = 1, SIZE(cells)
    ans = ans//"  "//PadLeft(cells(jj), widths(jj))
  END DO
END FUNCTION PlainRow

!----------------------------------------------------------------------------
!                                                                   CardRule
!----------------------------------------------------------------------------

! Returns a horizontal line of the box, with escape codes.

FUNCTION CardRule(left, mid, right, widths) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: left
  !! character at the left end
  CHARACTER(*), INTENT(IN) :: mid
  !! character between two columns
  CHARACTER(*), INTENT(IN) :: right
  !! character at the right end
  INTEGER(I4B), INTENT(IN) :: widths(:)
  !! widths of the columns
  CHARACTER(:), ALLOCATABLE :: ans
  !! line
  INTEGER(I4B) :: jj

  ans = left
  DO jj = 1, SIZE(widths)
    IF (jj .GT. 1) ans = ans//mid
    ans = ans//REPEAT(UTF8_HLINE, widths(jj) + 2)
  END DO
  ans = ApplyColorStyle(ans//right, CARD_BORDER)
END FUNCTION CardRule

!----------------------------------------------------------------------------
!                                                                CardHeadRow
!----------------------------------------------------------------------------

! Returns the row of the box with the names of the columns.

FUNCTION CardHeadRow(head, widths) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: head(:)
  !! names of the columns
  INTEGER(I4B), INTENT(IN) :: widths(:)
  !! widths of the columns
  CHARACTER(:), ALLOCATABLE :: ans
  !! row, with escape codes
  CHARACTER(:), ALLOCATABLE :: bar
  INTEGER(I4B) :: jj

  bar = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
  ans = bar
  DO jj = 1, SIZE(head)
    ans = ans//ApplyColorStyle(" "//PadLeft(head(jj), widths(jj))//" ", &
                               CARD_COLNUM)//bar
  END DO
END FUNCTION CardHeadRow

!----------------------------------------------------------------------------
!                                                                    CardRow
!----------------------------------------------------------------------------

! Returns one row of the box. A band has a grey background.

FUNCTION CardRow(cells, widths, nid, isband) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: cells(:)
  !! text of the columns
  INTEGER(I4B), INTENT(IN) :: widths(:)
  !! widths of the columns
  INTEGER(I4B), INTENT(IN) :: nid
  !! number of columns at the left that hold row numbers
  LOGICAL(LGT), INTENT(IN) :: isband
  !! true for a grey background
  CHARACTER(:), ALLOCATABLE :: ans
  !! row, with escape codes
  CHARACTER(:), ALLOCATABLE :: bar
  TYPE(DisplayColorStyle_) :: st
  INTEGER(I4B) :: jj

  st = CARD_BORDER
  IF (isband) st%bg = CARD_ZEBRA_BG
  bar = ApplyColorStyle(UTF8_VLINE, st)

  ans = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
  DO jj = 1, SIZE(cells)
    IF (jj .LE. nid) THEN
      st = CARD_ROWNUM
    ELSE
      st = GetEntryStyle(GetEntryKind(cells(jj), ""))
    END IF
    IF (isband) THEN
      IF (LEN_TRIM(st%fg) .EQ. 0) st%fg = CARD_ZEBRA%fg
      IF (LEN_TRIM(st%bg) .EQ. 0) st%bg = CARD_ZEBRA_BG
    END IF
    IF (jj .GT. 1) ans = ans//bar
    ans = ans//ApplyColorStyle(" "//PadLeft(cells(jj), widths(jj))//" ", &
                               st)
  END DO
  ans = ans//ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
END FUNCTION CardRow

!----------------------------------------------------------------------------
!                                                                    DotsRow
!----------------------------------------------------------------------------

! Returns the row that stands for the hidden rows.

FUNCTION DotsRow(widths, iscard) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: widths(:)
  !! widths of the columns
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(:), ALLOCATABLE :: ans
  !! row
  CHARACTER(:), ALLOCATABLE :: bar
  INTEGER(I4B) :: jj

  IF (.NOT. iscard) THEN
    ans = PlainRow(SPREAD(":", 1, SIZE(widths)), widths)
    RETURN
  END IF

  bar = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
  ans = bar
  DO jj = 1, SIZE(widths)
    ! The dots fill one column on the terminal, but three characters
    ans = ans//ApplyColorStyle(REPEAT(" ", widths(jj))//UTF8_VDOTS//" ", &
                               DISPCOLOR_ELLIPSIS)//bar
  END DO
END FUNCTION DotsRow

END MODULE DisplayTableUtility

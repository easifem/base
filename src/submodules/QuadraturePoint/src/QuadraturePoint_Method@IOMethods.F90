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
! date: 3 March 2021
! summary: This submodule contains the IO method for [[QuadraturePoint_]]

SUBMODULE(QuadraturePoint_Method) IOMethods
USE DisplayCardUtility, ONLY: CARD_BORDER
USE DisplayCardUtility, ONLY: CARD_CHIP_HIGH
USE DisplayCardUtility, ONLY: CARD_CHIP_PLAIN
USE DisplayCardUtility, ONLY: CARD_COLNUM
USE DisplayCardUtility, ONLY: CARD_ROWNUM
USE DisplayCardUtility, ONLY: CARD_ZEBRA
USE DisplayCardUtility, ONLY: CARD_ZEBRA_BG
USE DisplayCardUtility, ONLY: GetCardChip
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
USE Display_Method, ONLY: CardName
USE Display_Method, ONLY: CardRound
USE Display_Method, ONLY: GetDisplayUnit
USE Display_Method, ONLY: SetDefaultSettings
USE Display_Method, ONLY: Tostring
USE Display_Method, ONLY: UseCard
USE Display_Method, ONLY: Util_Display => Display
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
USE MdEncode_Method, ONLY: Util_MdEncode => MdEncode
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE

IMPLICIT NONE

INTEGER(I4B), PARAMETER :: CELL_LEN = 32
!! number of characters of a formatted number

INTEGER(I4B), PARAMETER :: MIN_ROW = 4
!! number of points shown at each end of a shortened table

CHARACTER(*), PARAMETER :: STAT_LABEL(3) = ["sum(w)", "min(w)", "max(w)"]
!! labels of the lines below the table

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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Formatted table of quadrature points
!
! Holds the text of the points that `Display` shows.
! The plain table and the card both use it.

TYPE :: QuadratureTable_
  INTEGER(I4B) :: cut = 0
  !! number of rows before the row of dots, 0 if every point is shown
  INTEGER(I4B) :: idWidth = 1
  !! width of the column with the point numbers
  INTEGER(I4B) :: colWidth = 1
  !! width of the columns with the coordinates and weights
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  !! numbers of the points shown
  CHARACTER(CELL_LEN), ALLOCATABLE :: head(:)
  !! names of the columns: `x1`, `x2`, and so on, then `w`
  CHARACTER(CELL_LEN), ALLOCATABLE :: cells(:, :)
  !! formatted entries, indexed as (column, row) of the table
  CHARACTER(CELL_LEN) :: stats(3) = ""
  !! sum, minimum and maximum of the weights
  CHARACTER(:), ALLOCATABLE :: npoints
  !! number of points, for example `"4 points"`
  CHARACTER(:), ALLOCATABLE :: nsd
  !! dimension of the points, for example `"2D"`
END TYPE QuadratureTable_

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
TYPE(QuadratureTable_) :: table
INTEGER(I4B) :: iunit
LOGICAL(LGT) :: isok, full_

CALL SetDefaultSettings()
iunit = GetDisplayUnit(unitno)

isok = ALLOCATED(obj%points)
IF (isok) isok = SIZE(obj%points) .GT. 0
IF (.NOT. isok) THEN
  CALL Util_Display(TRIM(msg)//" (empty)", unitno=iunit, advance=.TRUE.)
  RETURN
END IF

full_ = .FALSE.
IF (PRESENT(full)) full_ = full
! A file (neither stdout nor stderr) always gets every point
IF ((iunit .NE. stdout) .AND. (iunit .NE. stderr)) full_ = .TRUE.

CALL SetQuadratureTable(table, obj%points, full_)

IF (UseCard(iunit)) THEN
  CALL DisplayCard(table, msg, iunit)
ELSE
  CALL DisplayPlain(table, msg, iunit)
END IF

END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                 MdEncode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MdEncode
INTEGER(I4B) :: ii, n, jj
TYPE(String), ALLOCATABLE :: rh(:), ch(:)

IF (.NOT. ALLOCATED(obj%points)) THEN
  ans = ""
  RETURN
END IF

n = SIZE(obj%points, 2)
ii = SIZE(obj, 1)
jj = SIZE(obj, 2)

ALLOCATE (rh(ii), ch(jj))

DO ii = 1, SIZE(rh) - 1
  rh(ii) = "`x"//tostring(ii)//"`"
END DO
rh(obj%txi + 1) = "w"

DO ii = 1, SIZE(ch)
  ch(ii) = "`p"//tostring(ii)//"`"
END DO

ans = Util_MdEncode(obj%points, rh=rh, ch=ch)

END PROCEDURE obj_MdEncode

!----------------------------------------------------------------------------
!                                                        SetQuadratureTable
!----------------------------------------------------------------------------

! Formats the points, the weights and the summary of the weights.
! `points` has at least one row and one column.

SUBROUTINE SetQuadratureTable(table, points, full)
  TYPE(QuadratureTable_), INTENT(INOUT) :: table
  !! table to fill
  REAL(DFP), INTENT(IN) :: points(:, :)
  !! points in columns, the last row holds the weights
  LOGICAL(LGT), INTENT(IN) :: full
  !! if true, the table has every point
  CHARACTER(8) :: fmt
  INTEGER(I4B) :: ii, jj, ncol, npt

  ncol = SIZE(points, 1)
  npt = SIZE(points, 2)

  IF (full .OR. (npt .LE. 2 * MIN_ROW)) THEN
    table%ids = [(ii, ii=1, npt)]
    table%cut = 0
  ELSE
    table%ids = [(ii, ii=1, MIN_ROW), (ii, ii=npt - MIN_ROW + 1, npt)]
    table%cut = MIN_ROW
  END IF

  ALLOCATE (table%head(ncol), table%cells(ncol, SIZE(table%ids)))

  DO jj = 1, ncol
    table%head(jj) = "x"//Tostring(jj)
    fmt = GetRealFormat(points(jj, :))
    DO ii = 1, SIZE(table%ids)
      table%cells(jj, ii) = FormatReal(points(jj, table%ids(ii)), fmt)
    END DO
  END DO
  table%head(ncol) = "w"

  ! fmt is now the format of the weights
  table%stats(1) = FormatReal(SUM(points(ncol, :)), fmt)
  table%stats(2) = FormatReal(MINVAL(points(ncol, :)), fmt)
  table%stats(3) = FormatReal(MAXVAL(points(ncol, :)), fmt)

  table%idWidth = LEN(Tostring(npt))
  table%colWidth = MAX(MAXVAL(LEN_TRIM(table%head)), &
                       MAXVAL(LEN_TRIM(table%cells)), &
                       MAXVAL(LEN_TRIM(table%stats)))

  table%npoints = Tostring(npt)//" points"
  IF (npt .EQ. 1) table%npoints = "1 point"
  table%nsd = Tostring(ncol - 1)//"D"
END SUBROUTINE SetQuadratureTable

!----------------------------------------------------------------------------
!                                                              GetRealFormat
!----------------------------------------------------------------------------

! Returns the format of a column: six decimals, or scientific notation if
! the largest finite absolute value is too small or too large for it.

PURE FUNCTION GetRealFormat(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! entries of the column
  CHARACTER(8) :: ans
  !! format, with the width `CELL_LEN`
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

! Returns `x` as left-adjusted text. A zero has no minus sign.

FUNCTION FormatReal(x, fmt) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  !! number
  CHARACTER(*), INTENT(IN) :: fmt
  !! format from `GetRealFormat`
  CHARACTER(CELL_LEN) :: ans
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
!                                                               DisplayPlain
!----------------------------------------------------------------------------

! Writes the table as plain text.

SUBROUTINE DisplayPlain(table, msg, iunit)
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table to write
  CHARACTER(*), INTENT(IN) :: msg
  !! title
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  CHARACTER(:), ALLOCATABLE :: aline, rule
  INTEGER(I4B) :: ii

  aline = "("//table%npoints//", "//table%nsd//")"
  IF (LEN_TRIM(msg) .GT. 0) aline = TRIM(msg)//"  "//aline
  CALL Util_Display(aline, unitno=iunit, advance=.TRUE.)

  aline = PlainRow("#", table%head, table)
  rule = REPEAT("-", LEN(aline))
  CALL Util_Display(aline, unitno=iunit, advance=.TRUE.)
  CALL Util_Display(rule, unitno=iunit, advance=.TRUE.)

  DO ii = 1, SIZE(table%ids)
    aline = PlainRow(Tostring(table%ids(ii)), table%cells(:, ii), table)
    CALL Util_Display(aline, unitno=iunit, advance=.TRUE.)

    IF (ii .EQ. table%cut) THEN
      aline = PlainRow(":", SPREAD(":", 1, SIZE(table%head)), table)
      CALL Util_Display(aline, unitno=iunit, advance=.TRUE.)
    END IF
  END DO

  CALL Util_Display(rule, unitno=iunit, advance=.TRUE.)

  DO ii = 1, SIZE(table%stats)
    aline = STAT_LABEL(ii)//"  "//PadLeft(table%stats(ii), table%colWidth)
    CALL Util_Display(aline, unitno=iunit, advance=.TRUE.)
  END DO
END SUBROUTINE DisplayPlain

!----------------------------------------------------------------------------
!                                                                   PlainRow
!----------------------------------------------------------------------------

! Returns one row of the plain table.

PURE FUNCTION PlainRow(id, cells, table) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: id
  !! text of the first column
  CHARACTER(*), INTENT(IN) :: cells(:)
  !! text of the other columns
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table with the column widths
  CHARACTER(:), ALLOCATABLE :: ans
  !! row
  INTEGER(I4B) :: jj

  ans = "  "//PadLeft(id, table%idWidth)
  DO jj = 1, SIZE(cells)
    ans = ans//"  "//PadLeft(cells(jj), table%colWidth)
  END DO
END FUNCTION PlainRow

!----------------------------------------------------------------------------
!                                                                DisplayCard
!----------------------------------------------------------------------------

! Writes the table as a card: a header line, a box with the points, and
! one chip per line with the summary of the weights.
! `UseCard` made sure that no item waits on `iunit`, so it writes directly.

SUBROUTINE DisplayCard(table, msg, iunit)
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table to write
  CHARACTER(*), INTENT(IN) :: msg
  !! title
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  CHARACTER(:), ALLOCATABLE :: note
  LOGICAL(LGT) :: isround
  INTEGER(I4B) :: ii, vkind

  isround = CardRound()
  note = ""
  IF (table%cut .GT. 0) note = "showing "//Tostring(SIZE(table%ids)) &
                               //" of "//table%npoints

  WRITE (iunit, "(A)") GetCardHeader(CardName(msg), table%npoints, &
                                     table%nsd, note, isround)
  WRITE (iunit, "(A)") CardRule(UTF8_TL, UTF8_TDOWN, UTF8_TR, table)
  WRITE (iunit, "(A)") CardHeadRow(table)
  WRITE (iunit, "(A)") CardRule(UTF8_TRIGHT, UTF8_CROSS, UTF8_TLEFT, table)

  DO ii = 1, SIZE(table%ids)
    WRITE (iunit, "(A)") CardRow(table, ii)
    IF (ii .EQ. table%cut) WRITE (iunit, "(A)") CardDotsRow(table)
  END DO

  WRITE (iunit, "(A)") CardRule(UTF8_BL, UTF8_TUP, UTF8_BR, table)

  DO ii = 1, SIZE(table%stats)
    vkind = CARD_CHIP_HIGH
    IF (ii .EQ. 1) vkind = CARD_CHIP_PLAIN
    WRITE (iunit, "(A)") GetCardChip(STAT_LABEL(ii)//" ", &
                                     PadLeft(table%stats(ii), &
                                             table%colWidth), &
                                     vkind, isround)
  END DO
END SUBROUTINE DisplayCard

!----------------------------------------------------------------------------
!                                                                   CardRule
!----------------------------------------------------------------------------

! Returns a horizontal line of the box.

FUNCTION CardRule(left, mid, right, table) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: left
  !! character at the left end
  CHARACTER(*), INTENT(IN) :: mid
  !! character between two columns
  CHARACTER(*), INTENT(IN) :: right
  !! character at the right end
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table with the column widths
  CHARACTER(:), ALLOCATABLE :: ans
  !! line, with escape codes

  ans = left//REPEAT(UTF8_HLINE, table%idWidth + 2)// &
        REPEAT(mid//REPEAT(UTF8_HLINE, table%colWidth + 2), &
               SIZE(table%head))//right
  ans = ApplyColorStyle(ans, CARD_BORDER)
END FUNCTION CardRule

!----------------------------------------------------------------------------
!                                                                CardHeadRow
!----------------------------------------------------------------------------

! Returns the row of the box with the names of the columns.

FUNCTION CardHeadRow(table) RESULT(ans)
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table with the names and widths of the columns
  CHARACTER(:), ALLOCATABLE :: ans
  !! row, with escape codes
  CHARACTER(:), ALLOCATABLE :: bar
  INTEGER(I4B) :: jj

  bar = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
  ans = bar//ApplyColorStyle(" "//PadLeft("#", table%idWidth)//" ", &
                             CARD_COLNUM)//bar
  DO jj = 1, SIZE(table%head)
    ans = ans//ApplyColorStyle(" "//PadLeft(table%head(jj), &
                                            table%colWidth)//" ", &
                               CARD_COLNUM)//bar
  END DO
END FUNCTION CardHeadRow

!----------------------------------------------------------------------------
!                                                                    CardRow
!----------------------------------------------------------------------------

! Returns the row of the box with one point.
! Every second row has a grey background.

FUNCTION CardRow(table, irow) RESULT(ans)
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table with the points
  INTEGER(I4B), INTENT(IN) :: irow
  !! row of the table
  CHARACTER(:), ALLOCATABLE :: ans
  !! row, with escape codes
  CHARACTER(:), ALLOCATABLE :: bar
  TYPE(DisplayColorStyle_) :: st
  LOGICAL(LGT) :: isband
  INTEGER(I4B) :: jj, ncol

  isband = MOD(irow, 2_I4B) .EQ. 0
  ncol = SIZE(table%head)

  st = CARD_BORDER
  IF (isband) st%bg = CARD_ZEBRA_BG
  bar = ApplyColorStyle(UTF8_VLINE, st)

  st = CARD_ROWNUM
  IF (isband) st%bg = CARD_ZEBRA_BG
  ans = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)// &
        ApplyColorStyle(" "//PadLeft(Tostring(table%ids(irow)), &
                                     table%idWidth)//" ", st)

  DO jj = 1, ncol
    st = GetEntryStyle(GetEntryKind(table%cells(jj, irow), ""))
    IF (isband) THEN
      IF (LEN_TRIM(st%fg) .EQ. 0) st%fg = CARD_ZEBRA%fg
      IF (LEN_TRIM(st%bg) .EQ. 0) st%bg = CARD_ZEBRA_BG
    END IF
    ans = ans//bar//ApplyColorStyle(" "//PadLeft(table%cells(jj, irow), &
                                                 table%colWidth)//" ", st)
  END DO

  ans = ans//ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
END FUNCTION CardRow

!----------------------------------------------------------------------------
!                                                                CardDotsRow
!----------------------------------------------------------------------------

! Returns the row of the box that stands for the hidden points.

FUNCTION CardDotsRow(table) RESULT(ans)
  TYPE(QuadratureTable_), INTENT(IN) :: table
  !! table with the column widths
  CHARACTER(:), ALLOCATABLE :: ans
  !! row, with escape codes
  CHARACTER(:), ALLOCATABLE :: bar
  INTEGER(I4B) :: jj

  bar = ApplyColorStyle(UTF8_VLINE, CARD_BORDER)
  ! The dots fill one column on the terminal, but three characters
  ans = bar//ApplyColorStyle(REPEAT(" ", table%idWidth)//UTF8_VDOTS//" ", &
                             DISPCOLOR_ELLIPSIS)//bar
  DO jj = 1, SIZE(table%head)
    ans = ans//ApplyColorStyle(REPEAT(" ", table%colWidth)// &
                               UTF8_VDOTS//" ", DISPCOLOR_ELLIPSIS)//bar
  END DO
END FUNCTION CardDotsRow

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE IOMethods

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
USE Display_Method, ONLY: CardRound
USE Display_Method, ONLY: GetDisplayUnit
USE Display_Method, ONLY: SetDefaultSettings
USE Display_Method, ONLY: Tostring
USE Display_Method, ONLY: UseCard
USE Display_Method, ONLY: Util_Display => Display
USE DisplayCardUtility, ONLY: CARD_CHIP_HIGH
USE DisplayCardUtility, ONLY: CARD_CHIP_PLAIN
USE DisplayCardUtility, ONLY: GetCardChip
USE DisplayTableUtility, ONLY: DISPTABLE_LEN
USE DisplayTableUtility, ONLY: DisplayTable
USE DisplayTableUtility, ONLY: DisplayTableHeader
USE DisplayTableUtility, ONLY: DisplayTableLine
USE DisplayTableUtility, ONLY: FormatReal
USE DisplayTableUtility, ONLY: GetRealFormat
USE DisplayTableUtility, ONLY: GetShownRows
USE DisplayTableUtility, ONLY: PadLeft
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
USE MdEncode_Method, ONLY: Util_MdEncode => MdEncode

IMPLICIT NONE

CHARACTER(*), PARAMETER :: STAT_LABEL(3) = ["sum(w)", "min(w)", "max(w)"]
!! labels of the lines below the table

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
INTEGER(I4B) :: iunit
LOGICAL(LGT) :: isok, full_

CALL SetDefaultSettings()
iunit = GetDisplayUnit(unitno)

isok = ALLOCATED(obj%points)
IF (isok) isok = (obj%nrow .GT. 0) .AND. (obj%ncol .GT. 0)
IF (.NOT. isok) THEN
  CALL Util_Display(TRIM(msg)//" (empty)", unitno=iunit, advance=.TRUE.)
  RETURN
END IF

full_ = .FALSE.
IF (PRESENT(full)) full_ = full
! A file (neither stdout nor stderr) always gets every point
IF ((iunit .NE. stdout) .AND. (iunit .NE. stderr)) full_ = .TRUE.

CALL DisplayPoints(obj%points(1:obj%nrow, 1:obj%ncol), msg, iunit, full_, &
                   UseCard(iunit))

END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                   MdEncode
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MdEncode
INTEGER(I4B) :: ii, jj
LOGICAL(LGT) :: isok
TYPE(String), ALLOCATABLE :: rh(:), ch(:)

isok = ALLOCATED(obj%points)
IF (isok) isok = (obj%nrow .GT. 0) .AND. (obj%ncol .GT. 0)
IF (.NOT. isok) THEN
  ans = ""
  RETURN
END IF

ii = obj%nrow
jj = obj%ncol

ALLOCATE (rh(ii), ch(jj))

DO ii = 1, SIZE(rh) - 1
  rh(ii) = "`x"//tostring(ii)//"`"
END DO
rh(obj%txi + 1) = "w"

DO ii = 1, SIZE(ch)
  ch(ii) = "`p"//tostring(ii)//"`"
END DO

ans = Util_MdEncode(obj%points(1:obj%nrow, 1:obj%ncol), rh=rh, ch=ch)

END PROCEDURE obj_MdEncode

!----------------------------------------------------------------------------
!                                                              DisplayPoints
!----------------------------------------------------------------------------

! Writes the title, the table of points and the summary of the weights.
! `points` has at least one row and one column.

SUBROUTINE DisplayPoints(points, msg, iunit, full, iscard)
  REAL(DFP), INTENT(IN) :: points(:, :)
  !! points in columns, the last row holds the weights
  CHARACTER(*), INTENT(IN) :: msg
  !! title
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: full
  !! if true, the table has every point
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(DISPTABLE_LEN), ALLOCATABLE :: head(:), cells(:, :)
  CHARACTER(DISPTABLE_LEN) :: stats(3)
  CHARACTER(:), ALLOCATABLE :: npoints, note, aline
  CHARACTER(8) :: fmt
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  INTEGER(I4B) :: ii, jj, ncol, npt, cut, width, vkind

  ncol = SIZE(points, 1)
  npt = SIZE(points, 2)
  CALL GetShownRows(npt, full, ids, cut)

  ! The first column holds the numbers of the points
  ALLOCATE (head(ncol + 1), cells(ncol + 1, SIZE(ids)))
  head(1) = "#"
  DO ii = 1, SIZE(ids)
    cells(1, ii) = Tostring(ids(ii))
  END DO

  DO jj = 1, ncol
    head(jj + 1) = "x"//Tostring(jj)
    fmt = GetRealFormat(points(jj, :))
    DO ii = 1, SIZE(ids)
      cells(jj + 1, ii) = FormatReal(points(jj, ids(ii)), fmt)
    END DO
  END DO
  head(ncol + 1) = "w"

  ! fmt is now the format of the weights
  stats(1) = FormatReal(SUM(points(ncol, :)), fmt)
  stats(2) = FormatReal(MINVAL(points(ncol, :)), fmt)
  stats(3) = FormatReal(MAXVAL(points(ncol, :)), fmt)

  ! All columns with numbers have the same width
  width = MAX(MAXVAL(LEN_TRIM(head)), MAXVAL(LEN_TRIM(cells)), &
              MAXVAL(LEN_TRIM(stats)))

  npoints = Tostring(npt)//" points"
  IF (npt .EQ. 1) npoints = "1 point"
  note = ""
  IF (iscard .AND. (cut .GT. 0)) note = "showing "// &
                                        Tostring(SIZE(ids))//" of "//npoints

  CALL DisplayTableHeader(msg, npoints, Tostring(ncol - 1)//"D", note, &
                          iunit, iscard)
  CALL DisplayTable(head, cells, iunit, iscard, nid=1, cuts=[cut], &
                    rules=[0], minWidth=width)

  DO ii = 1, SIZE(stats)
    IF (iscard) THEN
      vkind = CARD_CHIP_HIGH
      IF (ii .EQ. 1) vkind = CARD_CHIP_PLAIN
      aline = GetCardChip(STAT_LABEL(ii)//" ", PadLeft(stats(ii), width), &
                          vkind, CardRound())
    ELSE
      aline = STAT_LABEL(ii)//"  "//PadLeft(stats(ii), width)
    END IF
    CALL DisplayTableLine(aline, iunit, iscard)
  END DO
END SUBROUTINE DisplayPoints

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE IOMethods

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

INTEGER(I4B) :: I
CHARACTER(3) :: orient_
LOGICAL(LGT) :: full_, stats_, rnd
INTEGER(I4B) :: ss
LOGICAL(LGT) :: isok, abool
INTEGER(I4B) :: k, idx(2 * minRow)
CHARACTER(:), ALLOCATABLE :: info, note, foot

CALL setDefaultSettings
!> main

! unitNo and orient fall back on the current display profile
I = GetDisplayUnit(unitNo)
orient_ = GetDisplayOrient(orient)
full_ = .FALSE.
stats_ = .FALSE.

IF (PRESENT(full)) full_ = full
IF (PRESENT(stats)) stats_ = stats
! A file (neither stdout nor stderr) always gets every entry
isok = (I .NE. stdout) .AND. (I .NE. stderr)
IF (isok) full_ = .TRUE.

ss = SIZE(val)
abool = ss .LE. (minRow + minRow)

IF (ss .GT. 0 .AND. UseCard(I, advance)) THEN
  ! A card: header line, box with the entries, chips with a summary
  rnd = CardRound()
  note = ""
  foot = ""
  IF (.NOT. (full_ .OR. abool)) note = "showing " &
    //TRIM(Int2Str(minRow + minRow))//" of "//TRIM(Int2Str(ss))
  IF (stats_ .OR. LEN(note) .GT. 0) foot = CardStats(val, rnd)
  CALL SetNextCard(GetCardHeader(CardName(msg), &
    TRIM(Int2Str(ss))//"-element", "Vector{"//TypeLabel(val(1))//"}", &
    note, rnd), foot, rnd)
  IF (LEN(note) .EQ. 0) THEN
    CALL DisplayValue(title="", x=val, unit=I, orient=orient_, &
                      style="NUMBER", advance=advance)
    RETURN
  END IF
  idx = [(k, k=1, minRow), (k, k=ss - minRow + 1, ss)]
  IF (orient_ .EQ. "row") THEN
    CALL SetNextCut(0, minRow, collab=idx)
  ELSE
    CALL SetNextCut(minRow, 0, rowlab=idx)
  END IF
  CALL DisplayValue(title="", x=val(idx), unit=I, orient=orient_, &
                    style="NUMBER", advance=advance)
  RETURN
END IF

IF (full_ .OR. abool) THEN
  CALL DisplayValue(title=msg, x=val, unit=I, orient=orient_, advance=advance)

ELSE
  ! One box with the first and last minRow entries and a cut between
  ! The title ends with the length and the type, e.g. "(30, Real64)"
  idx = [(k, k=1, minRow), (k, k=ss - minRow + 1, ss)]
  info = "("//TRIM(Int2Str(ss))//", "//TypeLabel(val(1))//")"
  IF (orient_ .EQ. "row") THEN
    CALL SetNextCut(0, minRow, collab=idx, ninfo=LEN(info))
  ELSE
    CALL SetNextCut(minRow, 0, rowlab=idx, ninfo=LEN(info))
  END IF
  CALL DisplayValue(title=ShapeTitle(msg, info), x=val(idx), unit=I, &
                    orient=orient_, advance=advance)
END IF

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

LOGICAL(LGT) :: full_, stats_, cutRow, cutCol, rnd
INTEGER(I4B) :: mm, nn, k, rowcut, colcut
INTEGER(I4B), ALLOCATABLE :: ir(:), ic(:)
CHARACTER(:), ALLOCATABLE :: info, note, foot

CALL setDefaultSettings
I = GetDisplayUnit(unitNo)

IF (PRESENT(full)) THEN
  full_ = full
ELSE
  full_ = .FALSE.
END IF
stats_ = .FALSE.
IF (PRESENT(stats)) stats_ = stats
! A file (neither stdout nor stderr) always gets every entry
IF ((I .NE. stdout) .AND. (I .NE. stderr)) THEN
  full_ = .TRUE.
END IF

mm = SIZE(val, 1)
nn = SIZE(val, 2)
! Rows and columns are shortened independently
cutRow = (.NOT. full_) .AND. (mm .GT. (minRow + minRow))
cutCol = (.NOT. full_) .AND. (nn .GT. (minCol + minCol))

IF (cutRow) THEN
  ir = [(k, k=1, minRow), (k, k=mm - minRow + 1, mm)]
  rowcut = minRow
ELSE
  ir = [(k, k=1, mm)]
  rowcut = 0
END IF
IF (cutCol) THEN
  ic = [(k, k=1, minCol), (k, k=nn - minCol + 1, nn)]
  colcut = minCol
ELSE
  ic = [(k, k=1, nn)]
  colcut = 0
END IF

IF (mm * nn .GT. 0 .AND. UseCard(I, advance)) THEN
  ! A card: header line, box with the entries, chips with a summary
  rnd = CardRound()
  note = ""
  foot = ""
  IF (cutRow) note = "showing "//TRIM(Int2Str(SIZE(ir)))//" of " &
                     //TRIM(Int2Str(mm))//" rows"
  IF (cutRow .AND. cutCol) note = note//" "//UTF8_VLINE//" "
  IF (cutCol) THEN
    IF (.NOT. cutRow) note = "showing "
    note = note//TRIM(Int2Str(SIZE(ic)))//" of "//TRIM(Int2Str(nn)) &
           //" cols"
  END IF
  IF (stats_ .OR. cutRow .OR. cutCol) THEN
    foot = CardStats(PACK(val, .TRUE.), rnd)
  END IF
  CALL SetNextCard(GetCardHeader(CardName(msg), &
    TRIM(Int2Str(mm))//UTF8_TIMES//TRIM(Int2Str(nn)), &
    "Matrix{"//TypeLabel(val(1, 1))//"}", note, rnd), foot, rnd)
  CALL SetNextCut(rowcut, colcut, rowlab=ir, collab=ic)
  CALL DisplayValue(title="", x=val(ir, ic), unit=I, style="NUMBER", &
                    advance=advance)
  RETURN
END IF

IF ((.NOT. cutRow) .AND. (.NOT. cutCol)) THEN
  CALL DisplayValue(title=msg, x=val, unit=I, advance=advance)
ELSE
  ! One box with the corner blocks and the cuts between them,
  ! so all entries share one format
  ! The title ends with the shape and the type, e.g. "(10x12, Real64)"
  info = "("//TRIM(Int2Str(mm))//"x"//TRIM(Int2Str(nn))//", " &
         //TypeLabel(val(1, 1))//")"
  CALL SetNextCut(rowcut, colcut, rowlab=ir, collab=ic, &
                  ninfo=LEN(info))
  CALL DisplayValue(title=ShapeTitle(msg, info), x=val(ir, ic), unit=I, &
                    advance=advance)
END IF

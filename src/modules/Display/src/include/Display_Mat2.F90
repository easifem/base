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

LOGICAL(LGT) :: full_, cutRow, cutCol
INTEGER(I4B) :: mm, nn, k, rowcut, colcut
INTEGER(I4B), ALLOCATABLE :: ir(:), ic(:)
CHARACTER(:), ALLOCATABLE :: info

CALL setDefaultSettings
I = GetDisplayUnit(unitNo)

IF (PRESENT(full)) THEN
  full_ = full
ELSE
  full_ = .FALSE.
END IF
! A file (neither stdout nor stderr) always gets every entry
IF ((I .NE. stdout) .AND. (I .NE. stderr)) THEN
  full_ = .TRUE.
END IF

mm = SIZE(val, 1)
nn = SIZE(val, 2)
! Rows and columns are shortened independently
cutRow = (.NOT. full_) .AND. (mm .GT. (minRow + minRow))
cutCol = (.NOT. full_) .AND. (nn .GT. (minCol + minCol))

IF ((.NOT. cutRow) .AND. (.NOT. cutCol)) THEN
  CALL DISP(title=msg, x=val, unit=I, advance=advance)
ELSE
  ! One box with the corner blocks and the cuts between them,
  ! so all entries share one format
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
  ! The title ends with the shape and the type, e.g. "(10x12, Real64)"
  info = "("//TRIM(Int2Str(mm))//"x"//TRIM(Int2Str(nn))//", " &
         //TypeLabel(val(1, 1))//")"
  CALL DISP_CUT_NEXT(rowcut, colcut, rowlab=ir, collab=ic, &
                     ninfo=LEN(info))
  CALL DISP(title=ShapeTitle(msg, info), x=val(ir, ic), unit=I, &
            advance=advance)
END IF

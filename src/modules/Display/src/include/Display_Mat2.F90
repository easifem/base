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
INTEGER(I4B) :: mm, nn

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
ELSE IF (.NOT. cutCol) THEN
  ! first and last minRow rows, all columns
  CALL DISP(title=msg, unit=I, advance="YES")
  CALL DISP(title="", x=val(1:minRow, :), unit=I, advance="YES")
  CALL Display("."//CHAR_LF//"."//CHAR_LF//".", unitNo=I, advance=.TRUE.)
  CALL DISP(title="", x=val(mm - minRow + 1:mm, :), unit=I, &
            advance=advance)
ELSE IF (.NOT. cutRow) THEN
  ! all rows, first and last minCol columns
  CALL DISP(title=msg, unit=I, advance="YES")
  CALL DISP(title="", x=val(:, 1:minCol), unit=I, advance="NO")
  CALL Display("...", unitNo=I, advance=.FALSE.)
  CALL DISP(title="", x=val(:, nn - minCol + 1:nn), unit=I, &
            advance=advance)
ELSE
  ! the four minRow by minCol corner blocks
  CALL DISP(title=msg, unit=I, advance="YES")
  CALL DISP(title="", x=val(1:minRow, 1:minCol), unit=I, advance="NO")
  CALL Display("...", unitNo=I, advance=.FALSE.)
  CALL DISP(title="", x=val(1:minRow, nn - minCol + 1:nn), unit=I, &
            advance="YES")
  CALL Display("."//CHAR_LF//"."//CHAR_LF//".", unitNo=I, advance=.TRUE.)
  CALL DISP(title="", x=val(mm - minRow + 1:mm, 1:minCol), unit=I, &
            advance="NO")
  CALL Display("...", unitNo=I, advance=.FALSE.)
  CALL DISP(title="", x=val(mm - minRow + 1:mm, nn - minCol + 1:nn), &
            unit=I, advance=advance)
END IF

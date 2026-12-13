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
LOGICAL(LGT) :: full_
INTEGER(I4B) :: ss
LOGICAL(LGT) :: isok, abool
INTEGER(I4B) :: k, idx(2 * minRow)

CALL setDefaultSettings
!> main

! unitNo and orient fall back on the current display profile
I = GetDisplayUnit(unitNo)
orient_ = GetDisplayOrient(orient)
full_ = .FALSE.

IF (PRESENT(full)) full_ = full
! A file (neither stdout nor stderr) always gets every entry
isok = (I .NE. stdout) .AND. (I .NE. stderr)
IF (isok) full_ = .TRUE.

ss = SIZE(val)
abool = ss .LE. (minRow + minRow)
IF (full_ .OR. abool) THEN
  CALL DISP(title=msg, x=val, unit=I, orient=orient_, advance=advance)

ELSE
  ! One box with the first and last minRow entries and a cut between
  idx = [(k, k=1, minRow), (k, k=ss - minRow + 1, ss)]
  IF (orient_ .EQ. "row") THEN
    CALL DISP_CUT_NEXT(0, minRow)
  ELSE
    CALL DISP_CUT_NEXT(minRow, 0)
  END IF
  CALL DISP(title=msg, x=val(idx), unit=I, orient=orient_, advance=advance)
END IF

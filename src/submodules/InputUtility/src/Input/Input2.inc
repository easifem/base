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

! Body of the vector and matrix versions of Input
! The result has the shape of default, so option must have it too

IF (.NOT. PRESENT(option)) THEN
  ans = default
  RETURN
END IF

#ifdef DEBUG_VER
IF (ANY(SHAPE(option) .NE. SHAPE(default))) THEN
  ERROR STOP "Input: shapes of option and default are different"
END IF
#endif

ans = option

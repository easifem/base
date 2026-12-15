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

INTEGER(I4B) :: na, nb, nm
!!
na = SIZE( A )
nb = SIZE( B )
!!
!! mask is not used when B is empty
!!
IF (nb .NE. 0 .AND. SIZE(mask) .NE. nb) THEN
  ERROR STOP "AppendUtility Append: SIZE(mask) is not SIZE(B)"
END IF
!!
nm = 0
IF ( nb .NE. 0 ) nm = COUNT(mask)
!!
CALL Reallocate( C, na + nm )
C(1:na) = A
IF ( nm .NE. 0 ) C(na + 1:) = PACK( B, mask )
!!
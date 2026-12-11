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

! mask is not used when ENTRY is empty
IF (SIZE(ENTRY) .NE. 0 .AND. SIZE(mask) .NE. SIZE(ENTRY)) THEN
  ERROR STOP "AppendUtility Append: SIZE(mask) is not SIZE(ENTRY)"
END IF

IF (.NOT. ALLOCATED(A)) THEN
  !!
  IF (SIZE(ENTRY) .NE. 0) THEN
    m = COUNT( mask )
    IF( m .NE. 0 ) THEN
      A = PACK( ENTRY, mask )
    ELSE
      ALLOCATE( A(0) )
    END IF
  ELSE
    ALLOCATE (A(0))
  END IF
  !!
ELSE
  !!
  IF (SIZE(ENTRY) .NE. 0) THEN
    m = COUNT( mask )
    IF( m .NE. 0 ) THEN
      n = SIZE(A)
      ALLOCATE (Dummy(n + m))
      Dummy(1:n) = A
      Dummy(n + 1:) = PACK( ENTRY, mask )
      CALL MOVE_ALLOC(From=Dummy, To=A)
    END IF
  END IF
END IF
!!


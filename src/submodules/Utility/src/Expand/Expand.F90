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
!!
!! temporary array
!!
INTEGER(I4B) :: lb
! lower bound of vec, vec can start at any index
INTEGER(I4B) :: chunk
! block size, at least 1
!!
chunk = MAX(chunk_size, 1_I4B)
!!
IF( PRESENT(val) ) THEN
  IF( ALLOCATED(vec) ) THEN
    IF( n .EQ. SIZE(vec)) THEN
      ! have to add another chunk:
      ALLOCATE(tmp(SIZE(vec)+chunk))
      tmp(1:SIZE(vec)) = vec
      CALL MOVE_ALLOC(tmp,vec)
    END IF
    n = n + 1
  ELSE
    ! the first element:
    ALLOCATE(vec(chunk))
    n = 1
  END IF
  lb = LBOUND(vec, 1)
  vec(lb + n - 1) = val
END IF
!!
!!
!!
IF (PRESENT(finished)) THEN
  IF (finished) THEN
    IF (.NOT. ALLOCATED(vec)) THEN
      ! no value was added:
      ALLOCATE(vec(0))
      n = 0
      RETURN
    END IF
    ! set vec to actual size (n):
    IF (ALLOCATED(tmp)) DEALLOCATE(tmp)
    ALLOCATE(tmp(n))
    lb = LBOUND(vec, 1)
    tmp(1:n) = vec(lb:lb + n - 1)
    CALL MOVE_ALLOC(tmp,vec)
  END IF
END IF
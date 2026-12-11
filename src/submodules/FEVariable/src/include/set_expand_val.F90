! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

! Grow obj%val, if it has fewer than obj%len entries.
! The old values are kept, and the new entries are zero.
! The submodules of FEVariable_SetMethod include this file. Each one
! defines _EXPAND_VAL_, the name of the procedure, because the names in
! sibling submodules should differ.

PURE SUBROUTINE _EXPAND_VAL_(obj)
  TYPE(FEVariable_), INTENT(INOUT) :: obj
  !! finite element variable, obj%len is the number of values needed

  REAL(DFP), ALLOCATABLE :: temp(:)
  INTEGER(I4B) :: oldsize
  LOGICAL(LGT) :: isok

  oldsize = 0
  isok = ALLOCATED(obj%val)
  IF (isok) THEN
    oldsize = SIZE(obj%val)
    IF (oldsize .GE. obj%len) RETURN
  END IF

  obj%capacity = fevaropt%capacityExpandFactor * obj%len
  ALLOCATE (temp(obj%capacity))
  IF (isok) temp(1:oldsize) = obj%val(1:oldsize)
  temp(oldsize + 1:) = 0.0_DFP
  CALL MOVE_ALLOC(from=temp, to=obj%val)
END SUBROUTINE _EXPAND_VAL_

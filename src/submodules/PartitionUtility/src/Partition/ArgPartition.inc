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


pivot = this(idx(left))
lo = left + 1
hi = right

! Both scans stop at entries equal to the pivot, so that equal entries
! are shared between the two parts.
DO
  ! this scan stops at left at the latest, because this(idx(left)) = pivot
  DO WHILE (this(idx(hi)) > pivot)
    hi = hi - 1
  END DO

  ! test lo <= hi first: Fortran may evaluate both sides of .AND.
  DO WHILE (lo <= hi)
    IF (this(idx(lo)) >= pivot) EXIT
    lo = lo + 1
  END DO

  IF (lo >= hi) EXIT

  CALL Swap(idx(lo), idx(hi))
  lo = lo + 1
  hi = hi - 1
END DO

! do not pass the same element twice to Swap
IF (hi /= left) CALL Swap(idx(left), idx(hi))
i = hi

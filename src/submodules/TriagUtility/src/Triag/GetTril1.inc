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

INTEGER(I4B) :: ii, jj, nrow, ncol, d

! skip the entries outside lu
nrow = MIN(SIZE(A, 1), SIZE(lu, 1))
ncol = MIN(SIZE(A, 2), SIZE(lu, 2))
! the triangle holds (ii, jj) with jj - ii <= d, that is
! ii >= jj - d; d is kept in [-nrow - 1, ncol] to avoid overflow
d = MAX(MIN(Input(default=0_I4B, option=diagNo), ncol), -nrow - 1)

lu = 0
DO jj = 1, ncol
  DO ii = MAX(1_I4B, jj - d), nrow
    lu(ii, jj) = A(ii, jj)
  END DO
END DO

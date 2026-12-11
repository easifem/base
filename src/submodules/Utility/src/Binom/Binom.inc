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

! Body of the specific procedures of Binom, for all kinds of n, k and ans

INTEGER(INT64) :: ii, m

ans = 0
IF (k .LT. 0) RETURN

m = k
IF (n .GE. 0) THEN
  IF (k .GT. n) RETURN
  ! C(n,k) = C(n,n-k), so the product never passes the largest coefficient
  m = MIN(m, n - m)
END IF

! The product comes before the division. The product is an integer that is
! a multiple of ii, so the quotient has no rounding error while the product
! is exactly representable.
ans = 1
DO ii = 1_INT64, m
  ans = ans * (n - ii + 1_INT64) / ii
END DO

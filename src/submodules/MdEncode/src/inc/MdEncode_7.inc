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

INTEGER(I4B) :: nc, nr, n, ii, m, jj
LOGICAL(LGT) :: norow, nocol
nc = SIZE(ch)
nr = SIZE(rh)
m = SIZE(val, 1)
n = SIZE(val, 2)

IF (nc .LT. n) THEN
  nocol = .TRUE.
ELSE
  nocol = .FALSE.
END IF

IF (nr .LT. m) THEN
  norow = .TRUE.
ELSE
  norow = .FALSE.
END IF

IF (norow .AND. (nocol .OR. n .EQ. 0)) THEN
  ans = MdEncode(val)
  RETURN
END IF

IF (norow .AND. (.NOT. nocol)) THEN
  ! | col-1 | col-2 | col-3 |
  ! | ---- | ----- | ----- |
  ! |  1  |   2   |     3 |

  ans = ivert

  DO ii = 1, n
    ans = ans//ch(ii)%chars()//avert
  END DO
  ans = ans//abr

  ans = ans//ivert
  DO ii = 1, n
    ans = ans//adash//avert
  END DO
  ans = ans//abr

  DO ii = 1, m
    ans = ans//ivert
    DO jj = 1, n
      ans = ans//mdencode(val(ii, jj))//avert
    END DO
    ans = ans//abr
  END DO
  ans = ans//abr
  RETURN
END IF

IF (nocol .AND. (.NOT. norow)) THEN
  ! |       |      |       |       |
  ! | ----- | ---- | ----- | ----- |
  ! | row-1 |  1  |   2   |     3  |
  ! | row-2 |  1  |   2   |     3  |
  ! | row-3 |  1  |   2   |     3 |

  ans = ivert//avert
  DO ii = 1, n
    ans = ans//ablank//avert
  END DO
  ans = ans//abr

  ans = ans//ivert//adash//avert
  DO ii = 1, n
    ans = ans//adash//avert
  END DO
  ans = ans//abr

  DO ii = 1, m
    ans = ans//ivert//rh(ii)%chars()//avert
    DO jj = 1, n
      ans = ans//mdencode(val(ii, jj))//avert
    END DO
    ans = ans//abr
  END DO
  ans = ans//abr
  RETURN
END IF

! |     | col-1 | col-2 | col-3 |
! | ----- | ---- | ----- | ----- |
! | row-1 |  1  |   2   |     3  |
! | row-2 |  1  |   2   |     3  |
! | row-3 |  1  |   2   |     3 |

ans = ivert//avert
DO ii = 1, n
  ans = ans//ch(ii)%chars()//avert
END DO
ans = ans//abr

ans = ans//ivert//adash//avert
DO ii = 1, n
  ans = ans//adash//avert
END DO
ans = ans//abr

DO ii = 1, m
  ans = ans//ivert//rh(ii)%chars()//avert
  DO jj = 1, n
    ans = ans//mdencode(val(ii, jj))//avert
  END DO
  ans = ans//abr
END DO
ans = ans//abr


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

INTEGER(I4B) :: nc, nr, n, ii
CHARACTER(:), ALLOCATABLE :: rowLabel
nc = SIZE(ch)
nr = SIZE(rh)
n = SIZE(val)

! label of the row in the layouts with one row, blank if rh is empty
rowLabel = ""
IF (nr .GT. 0) rowLabel = rh(1)%chars()

SELECT CASE (nc)
CASE (1)

  IF (nr .EQ. n) THEN

    ans = ivert//avert//ch(1)%chars()//evert//abr
    ans = ans// &
        & ivert//adash//avert//adash//evert//abr

    DO ii = 1, n
      ans = ans// &
          & ivert//rh(ii)%chars()//avert//mdencode(val(ii))//evert//abr
    END DO
    ans = ans//abr

  ELSE

    IF (ch(1)%LEN_TRIM() .EQ. 0_I4B) THEN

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

      ans = ans//ivert//rowLabel//avert

      DO ii = 1, n
        ans = ans//mdencode(val(ii))//avert
      END DO
      ans = ans//abr
    ELSE

      ans = ivert//ch(1)%chars()//evert//abr
      ans = ans// &
          & ivert//adash//evert//abr

      DO ii = 1, n
        ans = ans// &
            & ivert//mdencode(val(ii))//evert//abr
      END DO
      ans = ans//abr
    END IF

  END IF

CASE default

  IF (nc .EQ. n) THEN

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

    ans = ans//ivert//rowLabel//avert

    DO ii = 1, n
      ans = ans//mdencode(val(ii))//avert
    END DO
    ans = ans//abr

  ELSE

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

    ans = ans//ivert//rowLabel//avert

    DO ii = 1, n
      ans = ans//mdencode(val(ii))//avert
    END DO
    ans = ans//abr

  END IF

END SELECT


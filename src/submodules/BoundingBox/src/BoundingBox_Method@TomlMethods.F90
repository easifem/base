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

SUBMODULE(BoundingBox_Method) TomlMethods
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE tomlf, ONLY: &
  ! & toml_error,  &
  ! & toml_load,  &
  ! & toml_parser_config,  &
  ! & toml_serialize,  &
  & toml_get => get_value, &
  & toml_len => len, &
  ! & toml_context,  &
  ! & toml_terminal,  &
  ! & toml_load,  &
  & toml_stat, &
  & toml_array
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE toml_get_bbox_r0
TYPE(toml_table), POINTER :: child
LOGICAL(LGT) :: isFound0

IF (LEN_TRIM(key) .EQ. 0) THEN
  isFound0 = .TRUE.
  CALL ReadBox(table=table, VALUE=VALUE, origin=origin, stat=stat)
ELSE
  child => NULL()
  CALL toml_get(table, key, child, origin=origin, stat=stat, &
                requested=.FALSE.)
  isFound0 = ASSOCIATED(child)
  IF (isFound0) THEN
    CALL ReadBox(table=child, VALUE=VALUE, origin=origin, stat=stat)
  END IF
  NULLIFY (child)
END IF

IF (PRESENT(isFound)) isFound = isFound0
END PROCEDURE toml_get_bbox_r0

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Reads the six limits of a box from the table that holds them
!
! A limit that cannot be read is 0. `stat` and `origin` describe the first
! limit that failed, or the last limit if none failed.

SUBROUTINE ReadBox(table, VALUE, origin, stat)
  TYPE(toml_table), INTENT(INOUT) :: table
  !! TOML table that holds the six limit keys
  TYPE(BoundingBox_), INTENT(INOUT) :: VALUE
  !! Bounding box read from the table
  INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: origin
  !! Origin of the first failed read, or of the last read
  INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: stat
  !! Status of the first failed read, or success

  CHARACTER(4), PARAMETER :: names(6) = &
                             ["xmin", "xmax", "ymin", "ymax", "zmin", "zmax"]
  REAL(DFP) :: lim(6)
  INTEGER(I4B) :: ii, stat0, origin0, firstStat, firstOrigin

  firstStat = toml_stat%success
  firstOrigin = 0

  DO ii = 1, 6
    lim(ii) = 0.0_DFP
    CALL toml_get(table, names(ii), lim(ii), origin=origin0, stat=stat0)
    IF (stat0 .NE. toml_stat%success) lim(ii) = 0.0_DFP

    IF (firstStat .EQ. toml_stat%success) THEN
      firstStat = stat0
      firstOrigin = origin0
    END IF
  END DO

  CALL Initiate(obj=VALUE, nsd=3_I4B, lim=lim)

  IF (PRESENT(stat)) stat = firstStat
  IF (PRESENT(origin)) origin = firstOrigin
END SUBROUTINE ReadBox

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE toml_get_bbox_r1
TYPE(toml_array), POINTER :: array
TYPE(toml_table), POINTER :: child
LOGICAL(LGT) :: isFound0
INTEGER(I4B) :: ii, tsize, stat0, origin0, firstStat, firstOrigin
CHARACTER(12) :: pos

child => NULL()
array => NULL()
isFound0 = .FALSE.
CALL DEALLOCATE (VALUE)

CALL toml_get(table, key, array, origin=firstOrigin, stat=firstStat, &
              requested=.FALSE.)

IF (ASSOCIATED(array)) THEN
  isFound0 = .TRUE.
  tsize = toml_len(array)
  ALLOCATE (VALUE(tsize))
  DO ii = 1, tsize
    CALL toml_get(array, ii, child, origin=origin0, stat=stat0)

    IF (ASSOCIATED(child)) THEN
      CALL ReadBox(table=child, VALUE=VALUE(ii), origin=origin0, stat=stat0)
    ELSE
      WRITE (pos, "(I0)") ii
      CALL ErrorMsg(msg="Element "//TRIM(pos)//" of the array "//key// &
                    " is not a table", &
                    routine="toml_get_bbox_r1()", &
                    line=__LINE__, unitno=stderr, file=__FILE__)
    END IF

    IF (firstStat .EQ. toml_stat%success) THEN
      firstStat = stat0
      firstOrigin = origin0
    END IF
  END DO
END IF

IF (PRESENT(stat)) stat = firstStat
IF (PRESENT(origin)) origin = firstOrigin
IF (PRESENT(isFound)) isFound = isFound0
NULLIFY (array, child)
END PROCEDURE toml_get_bbox_r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE TomlMethods

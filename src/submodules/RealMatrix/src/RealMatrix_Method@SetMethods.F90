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

SUBMODULE(RealMatrix_Method) SetMethods
USE GlobalData, ONLY: MATRIX_DIAGONAL
USE GlobalData, ONLY: MATRIX_ROW
USE GlobalData, ONLY: MATRIX_COLUMN
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 setValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set1
obj%val = val
CALL SetTotalDimension(obj, 2_I4B)
END PROCEDURE obj_Set1

!----------------------------------------------------------------------------
!                                                                 setValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set2
obj%val(row, col) = val
END PROCEDURE obj_Set2

!----------------------------------------------------------------------------
!                                                                 setValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set3
obj%val(row, col) = val
END PROCEDURE obj_Set3

!----------------------------------------------------------------------------
!                                                                 setValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set4
INTEGER(I4B) :: i, tsize

SELECT CASE (ExtraOption)

CASE (MATRIX_DIAGONAL)
  ! diagonal
  tsize = DiagonalLength(SIZE(obj%val, 1), SIZE(obj%val, 2), indx)
  IF (indx .LT. 0) THEN
    DO i = 1, tsize
      obj%val(i - indx, i) = val(i)
    END DO
  ELSE
    DO i = 1, tsize
      obj%val(i, i + indx) = val(i)
    END DO
  END IF

CASE (MATRIX_ROW)
  ! row
  IF (indx .LE. SIZE(obj%val, 1)) THEN
    obj%val(indx, 1:SIZE(val)) = val
  END IF

CASE (MATRIX_COLUMN)
  IF (indx .LE. SIZE(obj%val, 2)) THEN
    obj%val(1:SIZE(val), indx) = val
  END IF

CASE DEFAULT
END SELECT
END PROCEDURE obj_Set4

!----------------------------------------------------------------------------
!                                                                  setValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set5
INTEGER(I4B) :: i, j, tsize

SELECT CASE (extraOption)

CASE (MATRIX_DIAGONAL)

  ! diagonal
  DO j = 1, SIZE(indx)
    tsize = DiagonalLength(SIZE(obj%val, 1), SIZE(obj%val, 2), indx(j))
    IF (indx(j) .LT. 0) THEN
      DO i = 1, tsize
        obj%val(i - indx(j), i) = val(i, j)
      END DO
    ELSE
      DO i = 1, tsize
        obj%val(i, i + indx(j)) = val(i, j)
      END DO
    END IF
  END DO

CASE (MATRIX_ROW)
  ! row
  DO j = 1, SIZE(indx)
    obj%val(indx(j), :) = val(j, :)
  END DO

CASE (MATRIX_COLUMN)
  ! col
  DO j = 1, SIZE(indx)
    obj%val(:, indx(j)) = val(:, j)
  END DO

CASE DEFAULT

END SELECT
END PROCEDURE obj_Set5

!----------------------------------------------------------------------------
!                                                                  setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set6
obj%val = val
END PROCEDURE obj_Set6

!----------------------------------------------------------------------------
!                                                             DiagonalLength
!----------------------------------------------------------------------------

!> summary: Number of entries in diagonal `indx` of an nrow x ncol matrix
!
! `indx = 0` is the main diagonal, `indx > 0` lies above it and
! `indx < 0` lies below it.
! Returns 0 if the diagonal lies outside the matrix.

PURE FUNCTION DiagonalLength(nrow, ncol, indx) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nrow, ncol
  !! number of rows and columns of the matrix
  INTEGER(I4B), INTENT(IN) :: indx
  !! diagonal number
  INTEGER(I4B) :: ans
  !! number of entries in the diagonal

  IF (indx .LT. 0) THEN
    ans = MIN(ncol, nrow + indx)
  ELSE
    ans = MIN(nrow, ncol - indx)
  END IF
  ans = MAX(ans, 0_I4B)
END FUNCTION DiagonalLength

END SUBMODULE SetMethods

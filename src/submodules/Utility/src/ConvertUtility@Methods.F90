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

SUBMODULE(ConvertUtility) Methods
USE BaseType, ONLY: dofopt => TypeDOFOpt
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                    Convert
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Convert1
CALL Reallocate(to, nns * tdof, nns * tdof)
CALL ConvertSafe(from=from, to=to, conversion=conversion, &
                 nns=nns, tdof=tdof)
END PROCEDURE obj_Convert1

!----------------------------------------------------------------------------
!                                                                   Convert_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Convert_1
nrow = nns * tdof
ncol = nns * tdof

! from and to can be larger than the matrix
CALL ConvertSafe(from=from(1:nrow, 1:ncol), to=to(1:nrow, 1:ncol), &
                 conversion=conversion, nns=nns, tdof=tdof)
END PROCEDURE obj_Convert_1

!----------------------------------------------------------------------------
!                                                             ConvertSafe
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ConvertSafe1
INTEGER(I4B) :: nOuter, nInner, rowOuter, rowInner, colOuter, colInner, &
                row, col, fromCol

! In to the inner index varies fastest, in from the outer index does.

SELECT CASE (conversion)
CASE (dofopt%conversionDofToNodes)
  ! The outer index is the node, the inner index is the dof
  nOuter = nns
  nInner = tdof

CASE (dofopt%conversionNodesToDOF)
  ! The outer index is the dof, the inner index is the node
  nOuter = tdof
  nInner = nns

CASE DEFAULT
  ! With one outer index the loops below copy from
  nOuter = 1
  nInner = nns * tdof

END SELECT

DO colOuter = 1, nOuter
  DO colInner = 1, nInner
    col = (colOuter - 1) * nInner + colInner
    fromCol = (colInner - 1) * nOuter + colOuter

    DO rowOuter = 1, nOuter
      DO rowInner = 1, nInner
        row = (rowOuter - 1) * nInner + rowInner
        to(row, col) = from((rowInner - 1) * nOuter + rowOuter, fromCol)
      END DO
    END DO

  END DO
END DO
END PROCEDURE obj_ConvertSafe1

!----------------------------------------------------------------------------
!                                                                   Convert
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Convert2
INTEGER(I4B) :: n1, n2, n3, n4

n1 = SIZE(from, 1)
n2 = SIZE(from, 2)
n3 = SIZE(from, 3)
n4 = SIZE(from, 4)
CALL Reallocate(to, n1 * n3, n2 * n4)
CALL Convert_(from=from, to=to, nrow=n1, ncol=n2)
END PROCEDURE obj_Convert2

!----------------------------------------------------------------------------
!                                                                   Convert_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Convert_2
INTEGER(I4B) :: a, b, r1, r2, c1, c2
INTEGER(I4B) :: dim1, dim2, dim3, dim4

dim1 = SIZE(from, 1)
dim2 = SIZE(from, 2)
dim3 = SIZE(from, 3)
dim4 = SIZE(from, 4)
nrow = dim1 * dim3
ncol = dim2 * dim4
c1 = 0
c2 = 0

DO b = 1, dim4
  c1 = c2 + 1
  c2 = b * dim2
  r1 = 0
  r2 = 0

  DO a = 1, dim3
    r1 = r2 + 1
    r2 = a * dim1
    to(r1:r2, c1:c2) = from(1:dim1, 1:dim2, a, b)
  END DO

END DO

END PROCEDURE obj_Convert_2

!----------------------------------------------------------------------------
!                                                                    Convert
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Convert3
INTEGER(I4B) :: n1, n2, n3, n4, n5, n6
n1 = SIZE(from, 1)
n2 = SIZE(from, 2)
n3 = SIZE(from, 3)
n4 = SIZE(from, 4)
n5 = SIZE(from, 5)
n6 = SIZE(from, 6)
CALL Reallocate(to, n1 * n3, n2 * n4, n5, n6)
CALL Convert_(from=from, to=to, dim1=n1, dim2=n2, dim3=n3, dim4=n4)
END PROCEDURE obj_Convert3

!----------------------------------------------------------------------------
!                                                                   Convert_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Convert_3
INTEGER(I4B) :: a, b
INTEGER(I4B) :: n1, n2, n3, n4, n5, n6

n1 = SIZE(from, 1)
n2 = SIZE(from, 2)
n3 = SIZE(from, 3)
n4 = SIZE(from, 4)
n5 = SIZE(from, 5)
n6 = SIZE(from, 6)

! Set dim1 and dim2 here, because the loops do not run if n5 or n6 is 0
dim1 = n1 * n3
dim2 = n2 * n4
dim3 = n5
dim4 = n6

DO b = 1, n6
  DO a = 1, n5
    CALL Convert_(from=from(1:n1, 1:n2, 1:n3, 1:n4, a, b), &
                  to=to(1:n1 * n3, 1:n2 * n4, a, b), &
                  nrow=dim1, ncol=dim2)
  END DO
END DO

END PROCEDURE obj_Convert_3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

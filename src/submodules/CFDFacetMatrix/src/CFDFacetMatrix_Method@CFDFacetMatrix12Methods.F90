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

SUBMODULE(CFDFacetMatrix_Method) CFDFacetMatrix12Methods
USE ElemshapeData_ProjectionMethods, ONLY: GetProjectionOfdNdXt
USE ElemshapeData_ScalarInterpolMethods, ONLY: GetInterpolation
USE ProductUtility, ONLY: OuterProd
USE ReallocateUtility, ONLY: Reallocate
USE RealMatrix_Method, ONLY: MakeDiagonalCopies
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
!----------------------------------------------------------------------------

MODULE PROCEDURE CFDFacetMatrix12_1
  !!
REAL(DFP), ALLOCATABLE :: realval(:), C1(:, :)
INTEGER(I4B) :: ips, nips, nns
  !!
nns = SIZE(elemsd%dNdXt, 1)
nips = SIZE(elemsd%dNdXt, 3)
CALL Reallocate(ans, nns, nns)
CALL getProjectionOfdNdXt( &
  & obj=elemsd, &
  & ans=C1, &
  & c=elemsd%normal)
realval = elemsd%js * elemsd%ws * elemsd%thickness
DO ips = 1, nips
  ans(:, :) = ans(:, :) &
    & + realval(ips) * OUTERPROD(C1(:, ips), C1(:, ips))
END DO
IF (PRESENT(nCopy)) CALL MakeDiagonalCopies(ans, nCopy)
  !!
END PROCEDURE CFDFacetMatrix12_1

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
!----------------------------------------------------------------------------

MODULE PROCEDURE CFDFacetMatrix12_2
  !!
REAL(DFP), ALLOCATABLE :: realval(:), C1(:, :)
INTEGER(I4B) :: ips, nips, nns
  !!
nns = SIZE(elemsd%dNdXt, 1)
nips = SIZE(elemsd%dNdXt, 3)
CALL Reallocate(ans, nns, nns)
CALL getProjectionOfdNdXt( &
  & obj=elemsd, &
  & ans=C1, &
  & c=elemsd%normal)
realval = elemsd%js * elemsd%ws * elemsd%thickness * mu * mu
DO ips = 1, nips
  ans(:, :) = ans(:, :) &
    & + realval(ips) * OUTERPROD(C1(:, ips), C1(:, ips))
END DO
IF (PRESENT(nCopy)) CALL MakeDiagonalCopies(ans, nCopy)
  !!
END PROCEDURE CFDFacetMatrix12_2

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
!----------------------------------------------------------------------------

MODULE PROCEDURE CFDFacetMatrix12_3
  !!
REAL(DFP), ALLOCATABLE :: realval(:), C1(:, :), taubar(:)
INTEGER(I4B) :: ips, nips, nns
  !!
nns = SIZE(elemsd%dNdXt, 1)
nips = SIZE(elemsd%dNdXt, 3)
CALL Reallocate(ans, nns, nns)
CALL getProjectionOfdNdXt( &
  & obj=elemsd, &
  & ans=C1, &
  & c=elemsd%normal)
CALL GetInterpolation(obj=elemsd, ans=taubar, val=tauvar)
realval = elemsd%js * elemsd%ws * elemsd%thickness * taubar * mu * mu
DO ips = 1, nips
  ans(:, :) = ans(:, :) &
    & + realval(ips) * OUTERPROD(C1(:, ips), C1(:, ips))
END DO
IF (PRESENT(nCopy)) CALL MakeDiagonalCopies(ans, nCopy)
  !!
END PROCEDURE CFDFacetMatrix12_3

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
!----------------------------------------------------------------------------

MODULE PROCEDURE CFDFacetMatrix12_4
  !!
REAL(DFP), ALLOCATABLE :: realval(:), C1(:, :), muBar(:)
INTEGER(I4B) :: ips, nips, nns
  !!
nns = SIZE(elemsd%dNdXt, 1)
nips = SIZE(elemsd%dNdXt, 3)
CALL Reallocate(ans, nns, nns)
CALL getProjectionOfdNdXt(obj=elemsd, ans=C1, c=elemsd%normal)
CALL getInterpolation(obj=elemsd, ans=muBar, val=mu)
realval = elemsd%js * elemsd%ws * elemsd%thickness * muBar * muBar
DO ips = 1, nips
  ans(:, :) = ans(:, :) &
    & + realval(ips) * OUTERPROD(C1(:, ips), C1(:, ips))
END DO
IF (PRESENT(nCopy)) CALL MakeDiagonalCopies(ans, nCopy)
  !!
END PROCEDURE CFDFacetMatrix12_4

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
!----------------------------------------------------------------------------

MODULE PROCEDURE CFDFacetMatrix12_5
  !!
REAL(DFP), ALLOCATABLE :: realval(:), C1(:, :), &
  & muBar(:), tauBar(:)
INTEGER(I4B) :: ips, nips, nns
  !!
nns = SIZE(elemsd%dNdXt, 1)
nips = SIZE(elemsd%dNdXt, 3)
CALL Reallocate(ans, nns, nns)
CALL getProjectionOfdNdXt(obj=elemsd, ans=C1, c=elemsd%normal)
CALL getInterpolation(obj=elemsd, ans=muBar, val=mu)
CALL getInterpolation(obj=elemsd, ans=tauBar, val=tauvar)
realval = elemsd%js * elemsd%ws * elemsd%thickness * tauBar * muBar * muBar
DO ips = 1, nips
  ans(:, :) = ans(:, :) &
    & + realval(ips) * OUTERPROD(C1(:, ips), C1(:, ips))
END DO
IF (PRESENT(nCopy)) CALL MakeDiagonalCopies(ans, nCopy)
  !!
END PROCEDURE CFDFacetMatrix12_5

END SUBMODULE CFDFacetMatrix12Methods

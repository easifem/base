! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>
!
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 2026-12-20
! summary: Statistics report about a sparse matrix
!
! The interfaces in `Sparsekit_IOMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_IOMethods`

SUBMODULE(Sparsekit_IOMethods) ReportMethods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE Sparsekit_FormatsMethods, ONLY: CSRToCSC
USE Sparsekit_StatisticsMethods, ONLY: CSRGetSymmetry
USE Sparsekit_StatisticsMethods, ONLY: CSCGetAverageColumnLength
USE Sparsekit_StatisticsMethods, ONLY: CSRGetBandPart
USE Sparsekit_StatisticsMethods, ONLY: CSRGetBandwidth
USE Sparsekit_StatisticsMethods, ONLY: CSCGetDiagonalDominance
USE Sparsekit_StatisticsMethods, ONLY: CSRGetDiagonalDistance
USE Sparsekit_StatisticsMethods, ONLY: CSRGetFrobeniusNorm
USE Sparsekit_StatisticsMethods, ONLY: GetImportantDiagonals
USE Sparsekit_StatisticsMethods, ONLY: CSCGetRowColumnLengths
USE Sparsekit_StatisticsMethods, ONLY: CSCGetTriangleCounts
USE Sparsekit_StatisticsMethods, ONLY: CSCGetSkylineSize
USE Sparsekit_UnaryMethods, ONLY: CSRGetBlockSize
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                              CSCDisplayInfo
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCDisplayInfo
! smallest percentage of the elements on an important diagonal
INTEGER(I4B), PARAMETER :: ipar1 = 1
REAL(DFP) :: av
REAL(DFP) :: bndav
REAL(DFP) :: ddomc
REAL(DFP) :: ddomr
REAL(DFP) :: dist
REAL(DFP) :: fan
REAL(DFP) :: fas
REAL(DFP) :: fnorm
INTEGER(I4B) :: i
INTEGER(I4B) :: iband
INTEGER(I4B) :: imatch
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: jb1
INTEGER(I4B) :: jb2
INTEGER(I4B) :: job
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: ml
INTEGER(I4B) :: mu
INTEGER(I4B) :: n2
INTEGER(I4B) :: nblk
INTEGER(I4B) :: ndiag
INTEGER(I4B) :: nlower
INTEGER(I4B) :: nnz
INTEGER(I4B) :: nsky
INTEGER(I4B) :: nupper
INTEGER(I4B) :: nzcol
INTEGER(I4B) :: nzmaxc
INTEGER(I4B) :: nzmaxr
INTEGER(I4B) :: nzminc
INTEGER(I4B) :: nzminr
INTEGER(I4B) :: nzrow
REAL(DFP) :: st
REAL(DFP) :: std
INTEGER(I4B) :: nzdiag
REAL(DFP) :: amx
LOGICAL(LGT) :: skew
LOGICAL(LGT) :: sym
REAL(DFP), ALLOCATABLE :: zeros(:)
REAL(DFP), ALLOCATABLE :: zeros_t(:)
REAL(DFP) :: dcount(20)
INTEGER(I4B) :: ioff(20)

CALL Display("## Information on a sparse matrix", unitNo=iout)
CALL Display("Title = "//TRIM(ADJUSTL(title)), unitNo=iout)
CALL Display("Key = "//TRIM(key), unitNo=iout)
CALL Display("Type = "//TYPE, unitNo=iout)
IF (.NOT. valued) CALL Display("Only the pattern is given", unitNo=iout)
nnz = ia(n + 1) - ia(1)
skew = TYPE(2:2) .EQ. 'Z' .OR. TYPE(2:2) .EQ. 'z'
sym = TYPE(2:2) .EQ. 'S' .OR. TYPE(2:2) .EQ. 's' .OR. skew

CALL Display("## Number of elements", unitNo=iout)
CALL Display(val=n, msg="Number of rows and columns = ", unitNo=iout)
CALL Display(val=nnz, msg="Number of nonzero elements = ", unitNo=iout)
job = 0
IF (valued) job = 1
ipos = 1
CALL CSRToCSC(n, job, ipos, a, ja, ia, ao, jao, iao)
CALL CSRToCSC(n, job, ipos, ao, jao, iao, a, ja, ia)
! computing max bandwith, max number of nonzero elements per column
! min nonzero elements per column/row, row/column diagonal dominance
! occurences, average distance of an element from diagonal, number of
! elemnts in lower and upper parts, ...
! jao will be modified later, so we call CSCGetSkylineSize here
CALL CSCGetSkylineSize(n, sym, ja, ia, jao, iao, nsky)
CALL CSCGetTriangleCounts(n, ja, ia, nlower, nupper, ndiag)
CALL CSCGetAverageColumnLength(n, ia, av, st)
! write out info
IF (sym) nupper = nlower
CALL Display(val=av, msg="Average number of elements in a column = ", &
             unitNo=iout)
CALL Display(val=st, msg="Standard deviation of this number = ", unitNo=iout)
IF (nupper .EQ. 0) CALL Display("The matrix is lower triangular", unitNo=iout)
IF (nlower .EQ. 0) CALL Display("The matrix is upper triangular", unitNo=iout)
CALL Display(val=nlower, msg="Elements in the strict lower part = ", &
             unitNo=iout)
CALL Display(val=nupper, msg="Elements in the strict upper part = ", &
             unitNo=iout)
CALL Display(val=ndiag, msg="Elements on the main diagonal = ", unitNo=iout)
CALL CSCGetRowColumnLengths(n, sym, ja, ia, iao, nzmaxc, nzminc, nzmaxr, &
  nzminr, nzcol, nzrow)
CALL Display(val=nzmaxc, msg="Elements in the longest column = ", unitNo=iout)
CALL Display(val=nzminc, msg="Elements in the shortest column = ", &
             unitNo=iout)
IF (.NOT. sym) THEN
  CALL Display(val=nzmaxr, msg="Elements in the longest row = ", unitNo=iout)
  CALL Display(val=nzminr, msg="Elements in the shortest row = ", unitNo=iout)
END IF
IF (nzcol .NE. 0) THEN
  CALL Display(val=nzcol, msg="Number of empty columns = ", unitNo=iout)
END IF
IF (nzrow .NE. 0) THEN
  CALL Display(val=nzrow, msg="Number of empty rows = ", unitNo=iout)
END IF
CALL CSCGetDiagonalDominance(n, sym, valued, a, ja, ia, ao, jao, iao, ddomc, &
  ddomr)
! symmetry and near symmetry - Frobenius  norms
CALL CSRGetDiagonalDistance(n, nnz, ja, ia, dist, std)
IF (valued) THEN
  CALL CSRGetFrobeniusNorm(n, sym, a, ja, ia, fnorm)
  CALL CSRGetSymmetry(n, sym, a, ja, ia, ao, jao, iao, imatch, av, fas, fan)
  IF (skew) THEN
    ! CSRGetSymmetry assumes a symmetric matrix
    fan = fas
    fas = 0.0_DFP
  END IF
  amx = 0.0_DFP
  DO k = 1, nnz
    amx = MAX(amx, ABS(a(k)))
  END DO
ELSE
  ! a and ao can be dummy arrays, and only the pattern is important here
  ALLOCATE (zeros(nnz), zeros_t(nnz))
  zeros = 0.0_DFP
  CALL CSRGetSymmetry(n, sym, zeros, ja, ia, zeros_t, jao, iao, imatch, av, &
    fas, fan)
END IF

CALL Display("## Symmetry and norms", unitNo=iout)
CALL Display(val=imatch, msg="Matching elements in symmetry = ", unitNo=iout)
CALL Display(val=av, msg="Relative number of matching elements = ", &
             unitNo=iout)
CALL Display(val=dist, msg="Average distance from the diagonal = ", &
             unitNo=iout)
CALL Display(val=std, msg="Standard deviation of the distance = ", &
             unitNo=iout)
IF (valued) THEN
  CALL Display(val=fnorm, msg="Frobenius norm of the matrix = ", unitNo=iout)
  CALL Display(val=fas, msg="Frobenius norm of the symmetric part = ", &
               unitNo=iout)
  CALL Display(val=fan, msg="Frobenius norm of the nonsymmetric part = ", &
               unitNo=iout)
  CALL Display(val=amx, msg="Largest magnitude of an element = ", unitNo=iout)
  CALL Display(val=100*ddomr, &
               msg="Percentage of diagonally dominant rows = ", unitNo=iout)
  CALL Display(val=100*ddomc, &
               msg="Percentage of diagonally dominant columns = ", &
               unitNo=iout)
END IF

! bandedness- main diagonals ----------------------- -
n2 = n + n - 1
DO i = 1, n2
  jao(i) = 0
END DO
DO i = 1, n
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  DO k = k1, k2
    j = ja(k)
    jao(n + i - j) = jao(n + i - j) + 1
  END DO
END DO
! the matrix is in CSC format, so the lower and upper parts change places
CALL CSRGetBandwidth(n, ja, ia, mu, ml, iband, bndav)

CALL Display("## Bandwidth and diagonals", unitNo=iout)
CALL Display(val=ml, msg="Lower bandwidth = ", unitNo=iout)
CALL Display(val=mu, msg="Upper bandwidth = ", unitNo=iout)
CALL Display(val=iband, msg="Largest bandwidth = ", unitNo=iout)
CALL Display(val=bndav, msg="Average bandwidth = ", unitNo=iout)
CALL Display(val=nsky, msg="Elements in skyline storage = ", unitNo=iout)
CALL CSRGetBandPart(n, ia, jao, 90, jb2)
CALL CSRGetBandPart(n, ia, jao, 80, jb1)
CALL Display(val=2*jb2 + 1, &
             msg="Width of the band with 90 percent of the elements = ", &
             unitNo=iout)
CALL Display(val=2*jb1 + 1, &
             msg="Width of the band with 80 percent of the elements = ", &
             unitNo=iout)
nzdiag = 0
n2 = n + n - 1
DO i = 1, n2
  IF (jao(i) .NE. 0) nzdiag = nzdiag + 1
END DO
CALL GetImportantDiagonals(n, nnz, jao, ipar1, ndiag, ioff, dcount)
CALL Display(val=nzdiag, msg="Number of diagonals with elements = ", &
             unitNo=iout)
CALL Display(val=ndiag, msg="Number of important diagonals = ", unitNo=iout)
IF (ndiag .GT. 0) THEN
  CALL Display("Offsets of these diagonals = "//ToString(ioff(1:ndiag)), &
               unitNo=iout)
  CALL Display("Accumulated percentages = "//ToString(dcount(1:ndiag)), &
               unitNo=iout)
END IF

! determine block size if matrix is a block matrix..
CALL CSRGetBlockSize(n, ja, ia, nblk)
IF (nblk .LE. 1) THEN
  CALL Display("The matrix has no block structure", unitNo=iout)
ELSE
  CALL Display(val=nblk, msg="Block size = ", unitNo=iout)
END IF
RETURN
END PROCEDURE CSCDisplayInfo

END SUBMODULE ReportMethods

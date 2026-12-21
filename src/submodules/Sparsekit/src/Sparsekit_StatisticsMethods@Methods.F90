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
! date: 2026-12-19
! summary: Information on a sparse matrix
!
! The interfaces in `Sparsekit_StatisticsMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_StatisticsMethods`

SUBMODULE(Sparsekit_StatisticsMethods) Methods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE Sparsekit_FormatsMethods, ONLY: CSRToCSC
USE Sparsekit_UnaryMethods, ONLY: MergeBlockPartitions
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                             CSRGetBandwidth
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetBandwidth
INTEGER(I4B) :: j0
INTEGER(I4B) :: j1
INTEGER(I4B) :: jminc
INTEGER(I4B) :: jmaxc
INTEGER(I4B) :: i

ml = -n
mu = -n
bndav = 0.0_DFP
iband = 0
DO i = 1, n
  j0 = ia(i)
  j1 = ia(i + 1) - 1
  ! an empty row has the width zero
  IF (j1 .LT. j0) CYCLE
  jminc = MINVAL(ja(j0:j1))
  jmaxc = MAXVAL(ja(j0:j1))
  ml = MAX(ml, i - jminc)
  mu = MAX(mu, jmaxc - i)
  iband = MAX(iband, jmaxc - jminc + 1)
  bndav = bndav + REAL(jmaxc - jminc + 1, DFP)
END DO
bndav = bndav/REAL(n, DFP)
RETURN
END PROCEDURE CSRGetBandwidth

!----------------------------------------------------------------------------
!                                                      CSCGetRowColumnLengths
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCGetRowColumnLengths
INTEGER(I4B) :: i
INTEGER(I4B) :: j0
INTEGER(I4B) :: j0r
INTEGER(I4B) :: j1r
INTEGER(I4B) :: indiag
INTEGER(I4B) :: k
INTEGER(I4B) :: j1
INTEGER(I4B) :: lenc
INTEGER(I4B) :: lenr

nzmaxc = 0
nzminc = n
nzmaxr = 0
nzminr = n
nzcol = 0
nzrow = 0
DO i = 1, n
  j0 = ia(i)
  j1 = ia(i + 1)
  j0r = iao(i)
  j1r = iao(i + 1)
  indiag = 0
  DO k = j0, j1 - 1
    IF (ja(k) .EQ. i) indiag = 1
  END DO
  lenc = j1 - j0
  lenr = j1r - j0r
  IF (sym) THEN
    lenc = lenc + lenr - indiag
    lenr = lenc
  END IF
  IF (lenc .LE. 0) nzcol = nzcol + 1
  nzmaxc = max0(nzmaxc, lenc)
  nzminc = min0(nzminc, lenc)
  IF (lenr .LE. 0) nzrow = nzrow + 1
  nzmaxr = max0(nzmaxr, lenr)
  nzminr = min0(nzminr, lenr)
END DO
RETURN
END PROCEDURE CSCGetRowColumnLengths

!----------------------------------------------------------------------------
!                                                     CSCGetDiagonalDominance
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCGetDiagonalDominance
INTEGER(I4B) :: i
INTEGER(I4B) :: j0
INTEGER(I4B) :: j1
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: aii
REAL(DFP) :: dsumr
REAL(DFP) :: dsumc

! count in real numbers
ddomc = 0.0
ddomr = 0.0
DO i = 1, n
  j0 = ia(i)
  j1 = ia(i + 1) - 1
  IF (valued) THEN
    aii = 0.0_DFP
    dsumc = 0.0_DFP
    DO k = j0, j1
      j = ja(k)
      IF (j .EQ. i) THEN
        aii = ABS(a(k))
      ELSE
        dsumc = dsumc + ABS(a(k))
      END IF
    END DO
    dsumr = 0.0_DFP
    DO k = iao(i), iao(i + 1) - 1
      IF (jao(k) .NE. i) dsumr = dsumr + ABS(ao(k))
    END DO
    ! each triangle has one part of the row
    IF (sym) THEN
      dsumc = dsumc + dsumr
      dsumr = dsumc
    END IF
    IF (dsumc .LE. aii) ddomc = ddomc + 1.0
    IF (dsumr .LE. aii) ddomr = ddomr + 1.0
  END IF
END DO
ddomr = ddomr/REAL(n, DFP)
ddomc = ddomc/REAL(n, DFP)
RETURN
END PROCEDURE CSCGetDiagonalDominance

!----------------------------------------------------------------------------
!                                                         CSRGetFrobeniusNorm
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetFrobeniusNorm
REAL(DFP) :: fdiag
INTEGER(I4B) :: i
INTEGER(I4B) :: k

fdiag = 0.0
fnorm = 0.0
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    IF (ja(k) .EQ. i) THEN
      fdiag = fdiag + a(k)**2
    ELSE
      fnorm = fnorm + a(k)**2
    END IF
  END DO
END DO
IF (sym) THEN
  fnorm = 2*fnorm + fdiag
ELSE
  fnorm = fnorm + fdiag
END IF
fnorm = SQRT(fnorm)
RETURN
END PROCEDURE CSRGetFrobeniusNorm

!----------------------------------------------------------------------------
!                                                              CSRGetSymmetry
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetSymmetry
INTEGER(I4B) :: i
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: k1
INTEGER(I4B) :: k1max
INTEGER(I4B) :: k2
INTEGER(I4B) :: k2max
INTEGER(I4B) :: nnz
REAL(DFP) :: fnorm
REAL(DFP) :: st

st = 0.0
nnz = ia(n + 1) - ia(1)
CALL CSRToCSC(n, 1, 1, a, ja, ia, ao, jao, iao)
skip_to_7_2: BLOCK
  IF (sym) THEN
    EXIT skip_to_7_2
  END IF
  st = 0.0_DFP
  fas = 0.0_DFP
  fan = 0.0_DFP
  imatch = 0
  DO i = 1, n
    k1 = ia(i)
    k2 = iao(i)
    k1max = ia(i + 1) - 1
    k2max = iao(i + 1) - 1
    skip_to_6_4: BLOCK
      repeat_from_5_3: DO
        IF (k1 .GT. k1max .OR. k2 .GT. k2max) THEN
          EXIT skip_to_6_4
        END IF
        j1 = ja(k1)
        j2 = jao(k2)
        skip_to_51_1: BLOCK
          IF (j1 .NE. j2) THEN
            EXIT skip_to_51_1
          END IF
          fas = fas + (a(k1) + ao(k2))**2
          fan = fan + (a(k1) - ao(k2))**2
          st = st + a(k1)**2
          imatch = imatch + 1
        END BLOCK skip_to_51_1
        k1 = k1 + 1
        k2 = k2 + 1
        IF (j1 .LT. j2) k2 = k2 - 1
        IF (j1 .GT. j2) k1 = k1 - 1
        CYCLE repeat_from_5_3
        EXIT repeat_from_5_3
      END DO repeat_from_5_3
    END BLOCK skip_to_6_4
    CONTINUE
  END DO
  fas = 0.25_DFP*fas
  fan = 0.25_DFP*fan
END BLOCK skip_to_7_2
CALL CSRGetFrobeniusNorm(n, sym, ao, jao, iao, fnorm)
IF (sym) THEN
  imatch = nnz
  fas = fnorm
  fan = 0.0_DFP
ELSE
  IF (imatch .EQ. nnz) THEN
    st = 0.0_DFP
  ELSE
    st = 0.5_DFP*(fnorm**2 - st)
    IF (st .LT. 0.0_DFP) st = 0.0_DFP
  END IF
  fas = SQRT(fas + st)
  fan = SQRT(fan + st)
END IF
IF (nnz .EQ. 0) THEN
  ! a zero matrix is symmetric
  av = 1.0_DFP
ELSE
  av = REAL(imatch, DFP)/REAL(nnz, DFP)
END IF
RETURN
END PROCEDURE CSRGetSymmetry

!----------------------------------------------------------------------------
!                                                      CSRGetDiagonalDistance
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetDiagonalDistance
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: j0
INTEGER(I4B) :: j1
INTEGER(I4B) :: k

dist = 0.0
std = 0.0
IF (nnz .EQ. 0) RETURN
DO i = 1, n
  j0 = ia(i)
  j1 = ia(i + 1) - 1
  DO k = j0, j1
    j = ja(k)
    dist = dist + REAL(iabs(j - i), DFP)
  END DO
END DO
dist = dist/REAL(nnz, DFP)
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    std = std + (dist - REAL(iabs(ja(k) - i), DFP))**2
  END DO
END DO
std = SQRT(std/REAL(nnz, DFP))
RETURN
END PROCEDURE CSRGetDiagonalDistance

!----------------------------------------------------------------------------
!                                                           CSCGetSkylineSize
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCGetSkylineSize
INTEGER(I4B) :: i
INTEGER(I4B) :: jminc
INTEGER(I4B) :: jminr
INTEGER(I4B) :: nskyl
INTEGER(I4B) :: nskyu

! upper part
nskyu = 0
! lower part
nskyl = 0
DO i = 1, n
  ! the skyline always contains the diagonal
  jminc = MIN(i, MINVAL(ja(ia(i):ia(i + 1) - 1)))
  jminr = MIN(i, MINVAL(jao(iao(i):iao(i + 1) - 1)))
  IF (sym) jminc = jminr
  nskyl = nskyl + i - jminr + 1
  nskyu = nskyu + i - jminc + 1
END DO
nsky = nskyl + nskyu - n
IF (sym) nsky = nskyl
RETURN
END PROCEDURE CSCGetSkylineSize

!----------------------------------------------------------------------------
!                                                        CSRGetDiagonalCounts
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetDiagonalCounts
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: n2

n2 = nrow + ncol - 1
DO i = 1, n2
  dist(i) = 0
END DO
DO i = 1, nrow
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  DO k = k1, k2
    j = ja(k)
    dist(nrow + j - i) = dist(nrow + j - i) + 1
  END DO
END DO
RETURN
END PROCEDURE CSRGetDiagonalCounts

!----------------------------------------------------------------------------
!                                                              CSRGetBandPart
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetBandPart
INTEGER(I4B) :: iacc
INTEGER(I4B) :: nnz

nnz = ia(n + 1) - ia(1)
iacc = dist(n)
band = 0
! real numbers avoid an integer overflow
DO WHILE (band .LT. n - 1 .AND. &
  REAL(iacc, DFP)*100 .LT. REAL(nnz, DFP)*nper)
  band = band + 1
  iacc = iacc + dist(n + band) + dist(n - band)
END DO
RETURN
END PROCEDURE CSRGetBandPart

!----------------------------------------------------------------------------
!                                                       GetImportantDiagonals
!----------------------------------------------------------------------------

MODULE PROCEDURE GetImportantDiagonals
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: itot
INTEGER(I4B) :: j
INTEGER(I4B) :: jmax
INTEGER(I4B) :: k
INTEGER(I4B) :: n2

n2 = n + n - 1
ndiag = 10
ndiag = min0(n2, ndiag)
itot = 0
ii = 0
! select the diagonals in decreasing order
repeat_from_40_2: DO
  jmax = 0
  i = 1
  DO k = 1, n2
    j = dist(k)
    skip_to_41_1: BLOCK
      IF (j .LT. jmax) THEN
        EXIT skip_to_41_1
      END IF
      i = k
      jmax = j
    END BLOCK skip_to_41_1
    CONTINUE
  END DO
  ! stop if the diagonal has less than ipar1 percent of the elements,
  ! or if it is empty. Real numbers avoid an integer overflow.
  IF (jmax .EQ. 0 .OR. &
    REAL(jmax, DFP)*100 .LT. REAL(nnz, DFP)*ipar1) THEN
    CONTINUE
    ndiag = ii
    RETURN
  END IF
  ii = ii + 1
  ioff(ii) = i - n
  dist(i) = -jmax
  itot = itot + jmax
  dcount(ii) = 100*REAL(itot, DFP)/REAL(nnz, DFP)
  IF (ii .LT. ndiag) THEN
    CYCLE repeat_from_40_2
  END IF
  EXIT repeat_from_40_2
END DO repeat_from_40_2
CONTINUE
ndiag = ii
RETURN
END PROCEDURE GetImportantDiagonals

!----------------------------------------------------------------------------
!                                                        CSCGetTriangleCounts
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCGetTriangleCounts
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k

nupper = 0
ndiag = 0
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (j .LT. i) nupper = nupper + 1
    IF (j .EQ. i) ndiag = ndiag + 1
  END DO
END DO
nlower = ia(n + 1) - 1 - nupper - ndiag
RETURN
END PROCEDURE CSCGetTriangleCounts

!----------------------------------------------------------------------------
!                                                   CSCGetAverageColumnLength
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCGetAverageColumnLength
INTEGER(I4B) :: i
INTEGER(I4B) :: j0
INTEGER(I4B) :: j1
INTEGER(I4B) :: lenc

st = 0.0_DFP
av = REAL(ia(n + 1) - 1, DFP)/REAL(n, DFP)
DO i = 1, n
  j0 = ia(i)
  j1 = ia(i + 1) - 1
  lenc = j1 + 1 - j0
  st = st + (REAL(lenc, DFP) - av)**2
END DO
st = SQRT(st/REAL(n, DFP))
RETURN
END PROCEDURE CSCGetAverageColumnLength

!----------------------------------------------------------------------------
!                                                              VBRDisplayInfo
!----------------------------------------------------------------------------

MODULE PROCEDURE VBRDisplayInfo
INTEGER(I4B) :: n
INTEGER(I4B) :: nb
INTEGER(I4B) :: nnz
INTEGER(I4B) :: nnzb
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: neq
INTEGER(I4B) :: num
INTEGER(I4B) :: nsize
INTEGER(I4B) :: bsiz(10)
INTEGER(I4B) :: freq(10)
INTEGER(I4B) :: maxneq

n = kvstr(nr + 1) - 1
nnz = ka(ia(nr + 1)) - ka(1)
nnzb = ia(nr + 1) - ia(1)
CALL Display("## Information on a VBR matrix", unitNo=iout)
CALL Display(val=n, msg="Number of rows = ", unitNo=iout)
CALL Display(val=nnz, msg="Number of nonzero elements = ", unitNo=iout)
CALL Display(val=REAL(nnz, DFP)/REAL(n, DFP), &
             msg="Average number of elements in a row = ", unitNo=iout)
CALL Display(val=nr, msg="Number of block rows = ", unitNo=iout)
CALL Display(val=nnzb, msg="Number of nonzero blocks = ", unitNo=iout)
CALL Display(val=REAL(nnzb, DFP)/REAL(nr, DFP), &
             msg="Average number of blocks in a block row = ", unitNo=iout)
! use the block rows of a rectangular matrix, or else a partition that fits
! the rows and the columns
IF (kvstr(nr + 1) .NE. kvstc(nc + 1)) THEN
  CALL Display("The matrix is not square. The sizes are of the block rows", &
               unitNo=iout)
  DO i = 1, nr + 1
    iwk(i) = kvstr(i)
  END DO
  nb = nr
ELSE
  CALL MergeBlockPartitions(nr, kvstr, nc, kvstc, nb, iwk)
  IF ((nr .NE. nc) .OR. (nc .NE. nb)) THEN
    CALL Display("The partitions of rows and columns are different", &
                 unitNo=iout)
    CALL Display(val=nb, &
                 msg="Number of block rows in the common partition = ", &
                 unitNo=iout)
  END IF
END IF
! count the blocks of each size
maxneq = 1
iwk(1 + nb + 2) = 0
DO i = 1, nb
  neq = iwk(i + 1) - iwk(i)
  IF (neq .GT. maxneq) THEN
    DO j = maxneq + 1, neq
      iwk(j + nb + 2) = 0
    END DO
    maxneq = neq
  END IF
  iwk(neq + nb + 2) = iwk(neq + nb + 2) + 1
END DO
! keep the 10 largest sizes
nsize = 0
DO i = maxneq, 1, -1
  IF (iwk(i + nb + 2) .NE. 0) THEN
    nsize = nsize + 1
    IF (nsize .LE. 10) THEN
      bsiz(nsize) = i
      freq(nsize) = iwk(i + nb + 2)
    END IF
  END IF
END DO
num = MIN(nsize, 10)
! print the block sizes
CALL Display(val=nsize, msg="Number of different block sizes = ", unitNo=iout)
CALL Display("Largest block sizes = "//ToString(bsiz(1:num)), unitNo=iout)
CALL Display("Number of blocks of these sizes = "//ToString(freq(1:num)), &
             unitNo=iout)
RETURN
END PROCEDURE VBRDisplayInfo

END SUBMODULE Methods

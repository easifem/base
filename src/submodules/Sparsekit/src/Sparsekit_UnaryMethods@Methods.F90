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
! summary: Operations on one sparse matrix
!
! The interfaces in `Sparsekit_UnaryMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_UnaryMethods`

SUBMODULE(Sparsekit_UnaryMethods) Methods
USE Sparsekit_AlgebraMethods, ONLY: CSRScaleColumns
USE Sparsekit_AlgebraMethods, ONLY: CSRScaleRows
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                             CSRGetSubmatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetSubmatrix
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: klen

nr = i2 - i1 + 1
nc = j2 - j1 + 1
IF (nr .LE. 0 .OR. nc .LE. 0) RETURN
klen = 0
! simple procedure. proceeds row-wise...
DO i = 1, nr
  ii = i1 + i - 1
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  iao(i) = klen + 1
  DO k = k1, k2
    j = ja(k)
    IF (j .GE. j1 .AND. j .LE. j2) THEN
      klen = klen + 1
      IF (job .EQ. 1) ao(klen) = a(k)
      jao(klen) = j - j1 + 1
    END IF
  END DO
END DO
iao(nr + 1) = klen + 1
RETURN
END PROCEDURE CSRGetSubmatrix

!----------------------------------------------------------------------------
!                                                                   CSRFilter
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRFilter
REAL(DFP) :: norm
REAL(DFP) :: loctol
INTEGER(I4B) :: indx
INTEGER(I4B) :: row
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

ierr = 0
indx = 1
DO row = 1, n
  k1 = ia(row)
  k2 = ia(row + 1) - 1
  ib(row) = indx
  SELECT CASE (job)
  CASE (2)
    norm = 0.0_DFP
    DO k = k1, k2
      norm = norm + a(k)*a(k)
    END DO
    norm = SQRT(norm)
  CASE (3)
    norm = 0.0_DFP
    DO k = k1, k2
      IF (ABS(a(k)) .GT. norm) THEN
        norm = ABS(a(k))
      END IF
    END DO
  CASE default
    norm = 1.0_DFP
  END SELECT
  loctol = drptol*norm
  DO k = k1, k2
    IF (ABS(a(k)) .GT. loctol) THEN
    IF (indx .GT. nlen) THEN
      ierr = row
      RETURN
    END IF
    b(indx) = a(k)
    jb(indx) = ja(k)
    indx = indx + 1
    END IF
  END DO
END DO
ib(n + 1) = indx
RETURN
END PROCEDURE CSRFilter

!----------------------------------------------------------------------------
!                                                                   MSRFilter
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRFilter
REAL(DFP) :: norm
REAL(DFP) :: loctol
INTEGER(I4B) :: indx
INTEGER(I4B) :: row
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

ierr = 0
indx = n + 2
DO row = 1, n
  k1 = ja(row)
  k2 = ja(row + 1) - 1
  jb(row) = indx
  b(row) = a(row)
  SELECT CASE (job)
  CASE (2)
    norm = a(row)**2
    DO k = k1, k2
      norm = norm + a(k)*a(k)
    END DO
    norm = SQRT(norm)
  CASE (3)
    norm = ABS(a(row))
    DO k = k1, k2
      norm = MAX(ABS(a(k)), norm)
    END DO
  CASE default
    norm = 1.0_DFP
  END SELECT
  loctol = drop*norm
  DO k = k1, k2
    IF (ABS(a(k)) .GT. loctol) THEN
    IF (indx .GT. nlen) THEN
      ierr = row
      RETURN
    END IF
    b(indx) = a(k)
    jb(indx) = ja(k)
    indx = indx + 1
    END IF
  END DO
END DO
jb(n + 1) = indx
RETURN
END PROCEDURE MSRFilter

!----------------------------------------------------------------------------
!                                                                     CSRSort
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRSort
INTEGER(I4B) :: row
INTEGER(I4B) :: i
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: rj

rj = 0.0
! for each row
DO row = 1, n
  ! scan row and do an insertion sort
  DO k = ia(row) + 1, ia(row + 1) - 1
    j = ja(k)
    IF (values) rj = a(k)
    i = k - 1;
    DO WHILE ((i .GE. ia(row)) .AND. (j .LT. ja(i)))
      ja(i + 1) = ja(i)
      IF (values) a(i + 1) = a(i)
      i = i - 1
      IF (i .EQ. 0) EXIT
    END DO
    ja(i + 1) = j
    IF (values) a(i + 1) = rj
  END DO
END DO
RETURN
END PROCEDURE CSRSort

!----------------------------------------------------------------------------
!                                                                  CSRCleanUp
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRCleanUp
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: ko
INTEGER(I4B) :: ipos
INTEGER(I4B) :: kfirst
INTEGER(I4B) :: klast
REAL(DFP) :: tmp

IF (job .LE. 0) RETURN
! .. eliminate duplicate entries
! array INDU is used as marker for existing indices, it is also the
! location of the entry.
! IWK is used to stored the old IA array.
! matrix is copied to squeeze out the space taken by the duplicated
! entries.
DO i = 1, nrow
  indu(i) = 0
  iwk(i) = ia(i)
END DO
iwk(nrow + 1) = ia(nrow + 1)
k = 1
DO i = 1, nrow
  ia(i) = k
  ipos = iwk(i)
  klast = iwk(i + 1)
  repeat_from_100_1: DO
    IF (ipos .LT. klast) THEN
      j = ja(ipos)
      IF (indu(j) .EQ. 0) THEN
        ! .. new entry ..
        IF (value2 .NE. 0) THEN
          IF (a(ipos) .NE. 0.0_DFP) THEN
            indu(j) = k
            ja(k) = ja(ipos)
            a(k) = a(ipos)
            k = k + 1
          END IF
        ELSE
          indu(j) = k
          ja(k) = ja(ipos)
          k = k + 1
        END IF
      ELSE IF (value2 .NE. 0) THEN
        ! .. duplicate entry ..
        a(indu(j)) = a(indu(j)) + a(ipos)
      END IF
      ipos = ipos + 1
      CYCLE repeat_from_100_1
    END IF
    EXIT repeat_from_100_1
  END DO repeat_from_100_1
  ! .. remove marks before working on the next row ..
  DO ipos = ia(i), k - 1
    indu(ja(ipos)) = 0
  END DO
END DO
ia(nrow + 1) = k
IF (job .LE. 1) RETURN
! .. partial ordering ..
! split the matrix into strict upper/lower triangular
! parts, INDU points to the the beginning of the upper part.
DO i = 1, nrow
  klast = ia(i + 1) - 1
  kfirst = ia(i)
  ! an empty row has no upper part
  IF (klast .LT. kfirst) THEN
    indu(i) = kfirst
    CYCLE
  END IF
  repeat_from_130_2: DO
    IF (klast .GT. kfirst) THEN
      IF (ja(klast) .LT. i .AND. ja(kfirst) .GE. i) THEN
        ! .. swap klast with kfirst ..
        j = ja(klast)
        ja(klast) = ja(kfirst)
        ja(kfirst) = j
        IF (value2 .NE. 0) THEN
          tmp = a(klast)
          a(klast) = a(kfirst)
          a(kfirst) = tmp
        END IF
      END IF
      IF (ja(klast) .GE. i) klast = klast - 1
      IF (ja(kfirst) .LT. i) kfirst = kfirst + 1
      CYCLE repeat_from_130_2
    END IF
    EXIT repeat_from_130_2
  END DO repeat_from_130_2
  IF (ja(klast) .LT. i) THEN
    indu(i) = klast + 1
  ELSE
    indu(i) = klast
  END IF
END DO
IF (job .LE. 2) RETURN
! .. order the entries according to column indices
! burble-sort is used
DO i = 1, nrow
  DO ipos = ia(i), indu(i) - 1
    DO j = indu(i) - 1, ipos + 1, -1
      k = j - 1
      IF (ja(k) .GT. ja(j)) THEN
        ko = ja(k)
        ja(k) = ja(j)
        ja(j) = ko
        IF (value2 .NE. 0) THEN
          tmp = a(k)
          a(k) = a(j)
          a(j) = tmp
        END IF
      END IF
    END DO
  END DO
  DO ipos = indu(i), ia(i + 1) - 1
    DO j = ia(i + 1) - 1, ipos + 1, -1
      k = j - 1
      IF (ja(k) .GT. ja(j)) THEN
        ko = ja(k)
        ja(k) = ja(j)
        ja(j) = ko
        IF (value2 .NE. 0) THEN
          tmp = a(k)
          a(k) = a(j)
          a(j) = tmp
        END IF
      END IF
    END DO
  END DO
END DO
RETURN
END PROCEDURE CSRCleanUp

!----------------------------------------------------------------------------
!                                                                     CSRCopy
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRCopy
INTEGER(I4B) :: kst
INTEGER(I4B) :: i
INTEGER(I4B) :: k

kst = ipos - ia(1)
DO i = 1, nrow + 1
  iao(i) = ia(i) + kst
END DO
DO k = ia(1), ia(nrow + 1) - 1
  jao(kst + k) = ja(k)
END DO
IF (job .NE. 1) RETURN
DO k = ia(1), ia(nrow + 1) - 1
  ao(kst + k) = a(k)
END DO
RETURN
END PROCEDURE CSRCopy

!----------------------------------------------------------------------------
!                                                                     MSRCopy
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRCopy
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, nrow + 1
  jao(i) = ja(i)
END DO
DO k = ja(1), ja(nrow + 1) - 1
  jao(k) = ja(k)
END DO
IF (job .NE. 1) RETURN
DO k = ja(1), ja(nrow + 1) - 1
  ao(k) = a(k)
END DO
DO k = 1, nrow
  ao(k) = a(k)
END DO
RETURN
END PROCEDURE MSRCopy

!----------------------------------------------------------------------------
!                                                               CSRGetElement
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetElement
INTEGER(I4B) :: ibeg
INTEGER(I4B) :: iend
INTEGER(I4B) :: imid
INTEGER(I4B) :: k

! initialization
iadd = 0
CSRGetElement = 0.0
ibeg = ia(i)
iend = ia(i + 1) - 1
! case where matrix is not necessarily sorted
IF (.NOT. sorted) THEN
  ! scan the row - exit as soon as a(i,j) is found
  DO k = ibeg, iend
    IF (ja(k) .EQ. j) THEN
      iadd = k
      IF (iadd .NE. 0) CSRGetElement = a(iadd)
      RETURN
    END IF
  END DO
! end unsorted case. begin sorted case
ELSE
  ! binary search in the positions ibeg to iend
  DO WHILE (ibeg .LE. iend)
    imid = (ibeg + iend)/2
    IF (ja(imid) .EQ. j) THEN
      iadd = imid
      EXIT
    ELSE IF (ja(imid) .GT. j) THEN
      iend = imid - 1
    ELSE
      ibeg = imid + 1
    END IF
  END DO
! end both cases
END IF
IF (iadd .NE. 0) CSRGetElement = a(iadd)
RETURN
END PROCEDURE CSRGetElement

!----------------------------------------------------------------------------
!                                                              CSRGetDiagonal
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetDiagonal
INTEGER(I4B) :: istart
INTEGER(I4B) :: iend
INTEGER(I4B) :: i
INTEGER(I4B) :: kold
INTEGER(I4B) :: k
INTEGER(I4B) :: kdiag
INTEGER(I4B) :: ko

istart = MAX(0, -ioff)
iend = MIN(nrow, ncol - ioff)
nlen = 0
DO i = 1, nrow
  idiag(i) = 0
  diag(i) = 0.0_DFP
END DO
! extract  diagonal elements
DO i = istart + 1, iend
  skip_to_6_1: BLOCK
    DO k = ia(i), ia(i + 1) - 1
      IF (ja(k) - i .EQ. ioff) THEN
        diag(i) = a(k)
        idiag(i) = k
        nlen = nlen + 1
        EXIT skip_to_6_1
      END IF
    END DO
  END BLOCK skip_to_6_1
  CONTINUE
END DO
IF (job .EQ. 0 .OR. nlen .EQ. 0) RETURN
! remove diagonal elements and rewind structure
ko = 0
DO i = 1, nrow
  kold = ko
  kdiag = idiag(i)
  DO k = ia(i), ia(i + 1) - 1
    IF (k .NE. kdiag) THEN
      ko = ko + 1
      a(ko) = a(k)
      ja(ko) = ja(k)
    END IF
  END DO
  ia(i) = kold + 1
END DO
! redefine ia(nrow+1)
ia(nrow + 1) = ko + 1
RETURN
END PROCEDURE CSRGetDiagonal

!----------------------------------------------------------------------------
!                                                             CSRGetDiagonal2
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetDiagonal2
INTEGER(I4B) :: i
INTEGER(I4B) :: k

nlen = 0
DO i = 1, nrow
  idiag(i) = 0
  diag(i) = 0.0_DFP
END DO

! only these rows can have an element on the diagonal
DO i = MAX(0, -ioff) + 1, MIN(nrow, ncol - ioff)
  columnLoop: DO k = ia(i), ia(i + 1) - 1
    IF (ja(k) - i .EQ. ioff) THEN
      diag(i) = a(k)
      idiag(i) = k
      nlen = nlen + 1
      EXIT columnLoop
    END IF
  END DO columnLoop
END DO
END PROCEDURE CSRGetDiagonal2

!----------------------------------------------------------------------------
!                                                         CSRTransposeInPlace
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRTransposeInPlace
INTEGER(I4B) :: i
INTEGER(I4B) :: inext
INTEGER(I4B) :: init
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: k
INTEGER(I4B) :: l
INTEGER(I4B) :: nnz
REAL(DFP) :: t
REAL(DFP) :: t1

ierr = 0
nnz = ia(nrow + 1) - 1
! determine column dimension
jcol = 0
DO k = 1, nnz
  jcol = MAX(jcol, ja(k))
END DO
IF (jcol .GT. ncol) THEN
  ierr = jcol
  RETURN
END IF
! convert to coordinate format. use iwk for row indices.
ncol = jcol
! without nonzeros, the transpose has no rows
IF (nnz .LE. 0) THEN
  ia(1) = 1
  RETURN
END IF
DO i = 1, nrow
  DO k = ia(i), ia(i + 1) - 1
    iwk(k) = i
  END DO
END DO
! find pointer array for transpose.
DO i = 1, ncol + 1
  ia(i) = 0
END DO
DO k = 1, nnz
  i = ja(k)
  ia(i + 1) = ia(i + 1) + 1
END DO
ia(1) = 1
DO i = 1, ncol
  ia(i + 1) = ia(i) + ia(i + 1)
END DO
! loop for a cycle in chasing process.
init = 1
k = 0
chase_cycles: DO
  t = a(init)
  i = ja(init)
  j = iwk(init)
  iwk(init) = -1
  DO
    k = k + 1
    l = ia(i)
    t1 = a(l)
    inext = ja(l)
    a(l) = t
    ja(l) = j
    ia(i) = l + 1
    IF (iwk(l) .LT. 0) EXIT
    t = t1
    i = inext
    j = iwk(l)
    iwk(l) = -1
    IF (k .GE. nnz) EXIT chase_cycles
  END DO
  DO
    init = init + 1
    IF (init .GT. nnz) EXIT chase_cycles
    IF (iwk(init) .GE. 0) EXIT
  END DO
END DO chase_cycles
CONTINUE
DO i = ncol, 1, -1
  ia(i + 1) = ia(i)
END DO
ia(1) = 1
RETURN
END PROCEDURE CSRTransposeInPlace

!----------------------------------------------------------------------------
!                                                                 CSRGetLower
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetLower
REAL(DFP) :: t
INTEGER(I4B) :: ko
INTEGER(I4B) :: kold
INTEGER(I4B) :: kdiag
INTEGER(I4B) :: k
INTEGER(I4B) :: i

! inititialize ko (pointer for output matrix)
ko = 0
DO i = 1, n
  kold = ko
  kdiag = 0
  DO k = ia(i), ia(i + 1) - 1
    skip_to_71_1: BLOCK
      IF (ja(k) .GT. i) THEN
        EXIT skip_to_71_1
      END IF
      ko = ko + 1
      ao(ko) = a(k)
      jao(ko) = ja(k)
      IF (ja(k) .EQ. i) kdiag = ko
    END BLOCK skip_to_71_1
    CONTINUE
  END DO
  skip_to_72_2: BLOCK
    IF (kdiag .EQ. 0 .OR. kdiag .EQ. ko) THEN
      EXIT skip_to_72_2
    END IF
    ! exchange
    t = ao(kdiag)
    ao(kdiag) = ao(ko)
    ao(ko) = t
    k = jao(kdiag)
    jao(kdiag) = jao(ko)
    jao(ko) = k
  END BLOCK skip_to_72_2
  iao(i) = kold + 1
END DO
! redefine iao(n+1)
iao(n + 1) = ko + 1
RETURN
END PROCEDURE CSRGetLower

!----------------------------------------------------------------------------
!                                                                 CSRGetUpper
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetUpper
REAL(DFP) :: t
INTEGER(I4B) :: ko
INTEGER(I4B) :: k
INTEGER(I4B) :: i
INTEGER(I4B) :: kdiag
INTEGER(I4B) :: kfirst

ko = 0
DO i = 1, n
  kfirst = ko + 1
  kdiag = 0
  DO k = ia(i), ia(i + 1) - 1
    skip_to_71_1: BLOCK
      IF (ja(k) .LT. i) THEN
        EXIT skip_to_71_1
      END IF
      ko = ko + 1
      ao(ko) = a(k)
      jao(ko) = ja(k)
      IF (ja(k) .EQ. i) kdiag = ko
    END BLOCK skip_to_71_1
    CONTINUE
  END DO
  skip_to_72_2: BLOCK
    IF (kdiag .EQ. 0 .OR. kdiag .EQ. kfirst) THEN
      EXIT skip_to_72_2
    END IF
    ! exchange
    t = ao(kdiag)
    ao(kdiag) = ao(kfirst)
    ao(kfirst) = t
    k = jao(kdiag)
    jao(kdiag) = jao(kfirst)
    jao(kfirst) = k
  END BLOCK skip_to_72_2
  iao(i) = kfirst
END DO
! redefine iao(n+1)
iao(n + 1) = ko + 1
RETURN
END PROCEDURE CSRGetUpper

!----------------------------------------------------------------------------
!                                                           CSRGetLowerLevels
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetLowerLevels
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: levi

DO i = 1, n
  levnum(i) = 0
END DO
! compute level of each node
nlev = 0
DO i = 1, n
  levi = 0
  DO j = ial(i), ial(i + 1) - 1
    levi = MAX(levi, levnum(jal(j)))
  END DO
  levi = levi + 1
  levnum(i) = levi
  nlev = MAX(nlev, levi)
END DO
! set data structure
DO j = 1, nlev + 1
  ilev(j) = 0
END DO
! count  number   of elements in each level
DO j = 1, n
  i = levnum(j) + 1
  ilev(i) = ilev(i) + 1
END DO
! set up pointer for  each  level
ilev(1) = 1
DO j = 1, nlev
  ilev(j + 1) = ilev(j) + ilev(j + 1)
END DO
! determine elements of each level
DO j = 1, n
  i = levnum(j)
  lev(ilev(i)) = j
  ilev(i) = ilev(i) + 1
END DO
! reset pointers backwards
DO j = nlev, 1, -1
  ilev(j + 1) = ilev(j)
END DO
ilev(1) = 1
RETURN
END PROCEDURE CSRGetLowerLevels

!----------------------------------------------------------------------------
!                                                                CSRApplyMask
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRApplyMask
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: nlen

ierr = 0
nlen = 0
DO j = 1, ncol
  iw(j) = .FALSE.
END DO
! unpack the mask for row ii in iw
DO ii = 1, nrow
  ! save pointer in order to be able to do things in place
  DO k = imask(ii), imask(ii + 1) - 1
    iw(jmask(k)) = .TRUE.
  END DO
  ! add umasked elemnts of row ii
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  ic(ii) = nlen + 1
  DO k = k1, k2
    j = ja(k)
    IF (iw(j)) THEN
      nlen = nlen + 1
      IF (nlen .GT. nzmax) THEN
        ierr = ii
        RETURN
      END IF
      jc(nlen) = j
      c(nlen) = a(k)
    END IF
  END DO
  DO k = imask(ii), imask(ii + 1) - 1
    iw(jmask(k)) = .FALSE.
  END DO
END DO
ic(nrow + 1) = nlen + 1
RETURN
END PROCEDURE CSRApplyMask

!----------------------------------------------------------------------------
!                                                              CSRPermuteRows
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRPermuteRows
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: ko
LOGICAL(LGT) :: values

values = (job .EQ. 1)
! determine pointers for output matix.
DO j = 1, nrow
  i = perm(j)
  iao(i + 1) = ia(j + 1) - ia(j)
END DO
! get pointers from lengths
iao(1) = 1
DO j = 1, nrow
  iao(j + 1) = iao(j + 1) + iao(j)
END DO
! copying
DO ii = 1, nrow
  ! old row = ii  -- new row = iperm(ii) -- ko = new pointer
  ko = iao(perm(ii))
  DO k = ia(ii), ia(ii + 1) - 1
    jao(ko) = ja(k)
    IF (values) ao(ko) = a(k)
    ko = ko + 1
  END DO
END DO
RETURN
END PROCEDURE CSRPermuteRows

!----------------------------------------------------------------------------
!                                                           CSRPermuteColumns
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRPermuteColumns
INTEGER(I4B) :: k
INTEGER(I4B) :: i
INTEGER(I4B) :: nnz

nnz = ia(nrow + 1) - 1
DO k = 1, nnz
  jao(k) = perm(ja(k))
END DO
! done with ja array. return if no need to touch values.
IF (job .NE. 1) RETURN
! else get new pointers -- and copy values too.
DO i = 1, nrow + 1
  iao(i) = ia(i)
END DO
DO k = 1, nnz
  ao(k) = a(k)
END DO
RETURN
END PROCEDURE CSRPermuteColumns

!----------------------------------------------------------------------------
!                                                                  CSRPermute
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRPermute
INTEGER(I4B) :: locjob

! locjob indicates whether or not real values must be copied.
locjob = MOD(job, 2)
! permute rows first
CALL CSRPermuteRows(nrow, a, ja, ia, ao, jao, iao, perm, locjob)
! then permute columns
locjob = 0
IF (job .LE. 2) THEN
  CALL CSRPermuteColumns(nrow, ao, jao, iao, ao, jao, iao, perm, locjob)
ELSE
  CALL CSRPermuteColumns(nrow, ao, jao, iao, ao, jao, iao, qperm, locjob)
END IF
RETURN
END PROCEDURE CSRPermute

!----------------------------------------------------------------------------
!                                                                CSRGetRowsAt
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetRowsAt
INTEGER(I4B) :: i
INTEGER(I4B) :: ko
INTEGER(I4B) :: irow
INTEGER(I4B) :: k
LOGICAL(LGT) :: values

values = (job .EQ. 1)
ko = ipos
ib(1) = ko
DO i = i1, i2
  irow = perm(i)
  DO k = ia(irow), ia(irow + 1) - 1
    IF (values) b(ko) = a(k)
    jb(ko) = ja(k)
    ko = ko + 1
  END DO
  ib(i - i1 + 2) = ko
END DO
RETURN
END PROCEDURE CSRGetRowsAt

!----------------------------------------------------------------------------
!                                                    CSRGetRowsPermuteColumns
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetRowsPermuteColumns
INTEGER(I4B) :: i
INTEGER(I4B) :: ko
INTEGER(I4B) :: irow
INTEGER(I4B) :: k
LOGICAL(LGT) :: values

values = (job .EQ. 1)
ko = ipos
ib(istart) = ko
DO i = i1, i2
  irow = rperm(i)
  DO k = ia(irow), ia(irow + 1) - 1
    IF (values) b(ko) = a(k)
    jb(ko) = cperm(ja(k))
    ko = ko + 1
  END DO
  ib(istart + i - i1 + 1) = ko
END DO
RETURN
END PROCEDURE CSRGetRowsPermuteColumns

!----------------------------------------------------------------------------
!                                                                  MSRPermute
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRPermute
INTEGER(I4B) :: j
INTEGER(I4B) :: n1
INTEGER(I4B) :: n2

n1 = nrow + 1
n2 = n1 + 1
CALL CSRPermute(nrow, a, ja, ja, ao(n2), jao(n2), jao, perm, perm, job)
jao(1) = n2
DO j = 1, nrow
  ao(perm(j)) = a(j)
  jao(j + 1) = jao(j + 1) + n1
END DO
RETURN
END PROCEDURE MSRPermute

!----------------------------------------------------------------------------
!                                                           PermuteRealVector
!----------------------------------------------------------------------------

MODULE PROCEDURE PermuteRealVector
INTEGER(I4B) :: ii
INTEGER(I4B) :: init
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: next
REAL(DFP) :: tmp
REAL(DFP) :: tmp1

init = 1
tmp = x(init)
ii = perm(init)
perm(init) = -perm(init)
k = 0
! loop
permutation_cycles: DO
  DO
    k = k + 1
    tmp1 = x(ii)
    x(ii) = tmp
    next = perm(ii)
    IF (next .LT. 0) EXIT
    IF (k .GT. n) EXIT permutation_cycles
    tmp = tmp1
    perm(ii) = -perm(ii)
    ii = next
  END DO
  DO
    init = init + 1
    IF (init .GT. n) EXIT permutation_cycles
    IF (perm(init) .GE. 0) EXIT
  END DO
  tmp = x(init)
  ii = perm(init)
  perm(init) = -perm(init)
END DO permutation_cycles
DO j = 1, n
  perm(j) = -perm(j)
END DO
RETURN
END PROCEDURE PermuteRealVector

!----------------------------------------------------------------------------
!                                                            PermuteIntVector
!----------------------------------------------------------------------------

MODULE PROCEDURE PermuteIntVector
INTEGER(I4B) :: ii
INTEGER(I4B) :: init
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: next
INTEGER(I4B) :: tmp
INTEGER(I4B) :: tmp1

init = 1
tmp = ix(init)
ii = perm(init)
perm(init) = -perm(init)
k = 0
! loop
permutation_cycles: DO
  DO
    k = k + 1
    tmp1 = ix(ii)
    ix(ii) = tmp
    next = perm(ii)
    IF (next .LT. 0) EXIT
    IF (k .GT. n) EXIT permutation_cycles
    tmp = tmp1
    perm(ii) = -perm(ii)
    ii = next
  END DO
  DO
    init = init + 1
    IF (init .GT. n) EXIT permutation_cycles
    IF (perm(init) .GE. 0) EXIT
  END DO
  tmp = ix(init)
  ii = perm(init)
  perm(init) = -perm(init)
END DO permutation_cycles
DO j = 1, n
  perm(j) = -perm(j)
END DO
RETURN
END PROCEDURE PermuteIntVector

!----------------------------------------------------------------------------
!                                                             CSRGetRowMaxAbs
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetRowMaxAbs
INTEGER(I4B) :: k2
INTEGER(I4B) :: i
INTEGER(I4B) :: k1
INTEGER(I4B) :: k
REAL(DFP) :: t
REAL(DFP) :: t1
REAL(DFP) :: t2

t = 0.0
t2 = 0.0
t1 = 0.0
DO i = 1, n
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  t = 0.0_DFP
  t2 = 1.0_DFP
  DO k = k1, k2
    t1 = ABS(a(k))
    IF (t1 .GT. t) t = t1
    IF (ja(k) .EQ. i) t2 = a(k)
  END DO
  ! largest magnitude in the row, with the sign of the diagonal entry
  dd(i) = SIGN(t, t2)
! we do not invert diag
END DO
RETURN
END PROCEDURE CSRGetRowMaxAbs

!----------------------------------------------------------------------------
!                                                     CSRGetDiagonalPositions
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetDiagonalPositions
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, n
  idiag(i) = 0
END DO
! sweep through data structure.
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    IF (ja(k) .EQ. i) idiag(i) = k
  END DO
END DO
RETURN
END PROCEDURE CSRGetDiagonalPositions

!----------------------------------------------------------------------------
!                                                               CSRDivideRows
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRDivideRows
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
REAL(DFP) :: t

skip_to_12_4: BLOCK
  skip_to_12_3: BLOCK
    skip_to_11_2: BLOCK
      skip_to_10_1: BLOCK
        SELECT CASE (job + 1)
        CASE (1)
          EXIT skip_to_12_3
        CASE (2)
          EXIT skip_to_11_2
        CASE (3)
          EXIT skip_to_10_1
        END SELECT
      END BLOCK skip_to_10_1
      DO j = 1, n
        k1 = ia(j)
        k2 = ia(j + 1) - 1
        t = 0.0_DFP
        DO k = k1, k2
          t = t + a(k)*a(k)
        END DO
        diag(j) = SQRT(t)
      END DO
      EXIT skip_to_12_4
    END BLOCK skip_to_11_2
    CONTINUE
    CALL CSRGetRowMaxAbs(n, a, ja, ia, diag)
  END BLOCK skip_to_12_3
END BLOCK skip_to_12_4
DO j = 1, n
  IF (diag(j) .NE. 0.0_DFP) THEN
    diag(j) = 1.0_DFP/diag(j)
  ELSE
    diag(j) = 1.0_DFP
  END IF
END DO
DO i = 1, n
  t = diag(i)
  DO k = ia(i), ia(i + 1) - 1
    a(k) = a(k)*t
  END DO
END DO
RETURN
END PROCEDURE CSRDivideRows

!----------------------------------------------------------------------------
!                                                       CSRSplitBlockDiagonal
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRSplitBlockDiagonal
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: jj
INTEGER(I4B) :: k
INTEGER(I4B) :: kb
INTEGER(I4B) :: ko
INTEGER(I4B) :: l
INTEGER(I4B) :: ltr
INTEGER(I4B) :: m

m = 1 + (n - 1)/nblk
! this version is sequential -- there is a more parallel version
! that goes through the structure twice ....
ltr = ((nblk - 1)*nblk)/2
l = m*ltr
DO i = 1, l
  bdiag(i) = 0.0_DFP
END DO
ko = 0
kb = 1
iao(1) = 1
DO jj = 1, m
  j1 = (jj - 1)*nblk + 1
  j2 = min0(n, j1 + nblk - 1)
  DO j = j1, j2
    DO i = ia(j), ia(j + 1) - 1
      k = ja(i)
      IF (k .LT. j1) THEN
        ko = ko + 1
        ao(ko) = a(i)
        jao(ko) = k
      ELSE IF (k .LT. j) THEN
        ! kb = (jj-1)*ltr+((j-j1)*(j-j1-1))/2+k-j1+1
        ! bdiag(kb) = a(i)
        bdiag(kb + k - j1) = a(i)
      END IF
    END DO
    kb = kb + j - j1
    iao(j + 1) = ko + 1
  END DO
END DO
RETURN
END PROCEDURE CSRSplitBlockDiagonal

!----------------------------------------------------------------------------
!                                                   CSRGetLowerUpperBandwidth
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetLowerUpperBandwidth
INTEGER(I4B) :: ldist
INTEGER(I4B) :: i
INTEGER(I4B) :: k

ml = -n
mu = -n
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    ldist = i - ja(k)
    ml = MAX(ml, ldist)
    mu = MAX(mu, -ldist)
  END DO
END DO
RETURN
END PROCEDURE CSRGetLowerUpperBandwidth

!----------------------------------------------------------------------------
!                                                             CSRGetBlockSize
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetBlockSize
INTEGER(I4B) :: i
INTEGER(I4B) :: i1
INTEGER(I4B) :: i2
INTEGER(I4B) :: iblk
INTEGER(I4B) :: imsg
INTEGER(I4B) :: irow
INTEGER(I4B) :: jf
INTEGER(I4B) :: jfirst
INTEGER(I4B) :: jl
INTEGER(I4B) :: jlast
INTEGER(I4B) :: jrow
INTEGER(I4B) :: nlen
INTEGER(I4B) :: len0
INTEGER(I4B) :: minlen

minlen = ia(2) - ia(1)
irow = 1
DO i = 2, nrow
  nlen = ia(i + 1) - ia(i)
  IF (nlen .LT. minlen) THEN
    minlen = nlen
    irow = i
  END IF
END DO
! candidates are all dividers of minlen
nblk = 1
IF (minlen .LE. 1) RETURN
DO iblk = minlen, 1, -1
  skip_to_99_2: BLOCK
    IF (MOD(minlen, iblk) .NE. 0) THEN
      EXIT skip_to_99_2
    END IF
    nlen = ia(2) - ia(1)
    len0 = nlen
    jfirst = ja(1)
    jlast = ja(ia(2) - 1)
    skip_to_99_1: BLOCK
      DO jrow = irow + 1, irow + nblk - 1
        i1 = ia(jrow)
        i2 = ia(jrow + 1) - 1
        nlen = i2 + 1 - i1
        jf = ja(i1)
        jl = ja(i2)
        IF (nlen .NE. len0 .OR. jf .NE. jfirst .OR. jl .NE. jlast) THEN
          EXIT skip_to_99_1
        END IF
      END DO
      ! check for this candidate
      CALL CSRCheckBlockSize(nrow, ja, ia, iblk, imsg)
      IF (imsg .EQ. 0) THEN
        ! block size found
        nblk = iblk
        RETURN
      END IF
    END BLOCK skip_to_99_1
  END BLOCK skip_to_99_2
  CONTINUE
END DO
RETURN
END PROCEDURE CSRGetBlockSize

!----------------------------------------------------------------------------
!                                                           CSRCheckBlockSize
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRCheckBlockSize
INTEGER(I4B) :: i
INTEGER(I4B) :: i1
INTEGER(I4B) :: ii
INTEGER(I4B) :: irow
INTEGER(I4B) :: j
INTEGER(I4B) :: j2
INTEGER(I4B) :: jstart
INTEGER(I4B) :: k
INTEGER(I4B) :: nlen
INTEGER(I4B) :: lena
INTEGER(I4B) :: nr

imsg = 0
IF (nblk .LE. 1) RETURN
nr = nrow/nblk
IF (nr*nblk .NE. nrow) THEN
  imsg = -1
  RETURN
END IF
! main loop
irow = 1
DO ii = 1, nr
  ! i1= starting position for group of nblk rows in original matrix
  i1 = ia(irow)
  j2 = i1
  ! lena = length of each row in that group  in the original matrix
  lena = ia(irow + 1) - i1
  ! len = length of each block-row in that group in the output matrix
  nlen = lena/nblk
  IF (nlen*nblk .NE. lena) THEN
    imsg = -3
    RETURN
  END IF
  ! for each row
  DO i = 1, nblk
    irow = irow + 1
    IF (ia(irow) - ia(irow - 1) .NE. lena) THEN
      imsg = -4
      RETURN
    END IF
    ! for each block
    DO k = 0, nlen - 1
      jstart = ja(i1 + nblk*k) - 1
      IF ((jstart/nblk)*nblk .NE. jstart) THEN
        imsg = -2
        RETURN
      END IF
      ! for each column
      DO j = 1, nblk
        IF (jstart + j .NE. ja(j2)) THEN
          imsg = -4
          RETURN
        END IF
        j2 = j2 + 1
      END DO
    END DO
  END DO
END DO
! went through all loops successfully:
RETURN
imsg = -1
RETURN
imsg = -2
RETURN
imsg = -3
RETURN
imsg = -4
RETURN
END PROCEDURE CSRCheckBlockSize

!----------------------------------------------------------------------------
!                                                          CSRGetDiagonalInfo
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetDiagonalInfo
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: n2

n2 = n + n - 1
DO i = 1, n2
  ind(i) = 0
END DO
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    ind(n + j - i) = ind(n + j - i) + 1
  END DO
END DO
! count the nonzero ones.
idiag = 0
DO k = 1, n2
  IF (ind(k) .NE. 0) idiag = idiag + 1
END DO
RETURN
END PROCEDURE CSRGetDiagonalInfo

!----------------------------------------------------------------------------
!                                                              CSRMatMulCount
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatMulCount
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jc
INTEGER(I4B) :: jr
INTEGER(I4B) :: k
INTEGER(I4B) :: last
INTEGER(I4B) :: ldg

DO k = 1, ncolb
  iw(k) = 0
END DO
DO k = 1, nrow
  ndegr(k) = 0
END DO
! method used: Transp(A) * A = sum [over i=1, nrow]  a(i)^T a(i)
! where a(i) = i-th row of  A. We must be careful not to add  the
! elements already accounted for.
DO ii = 1, nrow
  ! for each row of A
  ldg = 0
  last = -1
  DO j = ia(ii), ia(ii + 1) - 1
    ! row number to be added:
    jr = ja(j)
    DO k = ib(jr), ib(jr + 1) - 1
      jc = jb(k)
      IF (iw(jc) .EQ. 0) THEN
        ! add one element to the linked list
        ldg = ldg + 1
        iw(jc) = last
        last = jc
      END IF
    END DO
  END DO
  ndegr(ii) = ldg
  ! reset iw to zero
  DO k = 1, ldg
    j = iw(last)
    iw(last) = 0
    last = j
  END DO
END DO
nnz = 0
DO ii = 1, nrow
  nnz = nnz + ndegr(ii)
END DO
RETURN
END PROCEDURE CSRMatMulCount

!----------------------------------------------------------------------------
!                                                                 CSRAddCount
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddCount
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jc
INTEGER(I4B) :: jr
INTEGER(I4B) :: k
INTEGER(I4B) :: last
INTEGER(I4B) :: ldg

DO k = 1, ncol
  iw(k) = 0
END DO
DO k = 1, nrow
  ndegr(k) = 0
END DO
DO ii = 1, nrow
  ldg = 0
  last = -1
  ! row of A
  DO j = ia(ii), ia(ii + 1) - 1
    jr = ja(j)
    ! add element to the linked list
    ldg = ldg + 1
    iw(jr) = last
    last = jr
  END DO
  ! row of B
  DO j = ib(ii), ib(ii + 1) - 1
    jc = jb(j)
    IF (iw(jc) .EQ. 0) THEN
      ! add one element to the linked list
      ldg = ldg + 1
      iw(jc) = last
      last = jc
    END IF
  END DO
  ! done with row ii.
  ndegr(ii) = ldg
  ! reset iw to zero
  DO k = 1, ldg
    j = iw(last)
    iw(last) = 0
    last = j
  END DO
END DO
nnz = 0
DO ii = 1, nrow
  nnz = nnz + ndegr(ii)
END DO
RETURN
END PROCEDURE CSRAddCount

!----------------------------------------------------------------------------
!                                                              CSRGetRowNorms
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetRowNorms
INTEGER(I4B) :: ii
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
REAL(DFP) :: scal

DO ii = 1, nrow
  ! compute the norm if each element.
  scal = 0.0_DFP
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  IF (nrm .EQ. 0) THEN
    DO k = k1, k2
      scal = MAX(scal, ABS(a(k)))
    END DO
  ELSE IF (nrm .EQ. 1) THEN
    DO k = k1, k2
      scal = scal + ABS(a(k))
    END DO
  ELSE
    DO k = k1, k2
      scal = scal + a(k)**2
    END DO
  END IF
  IF (nrm .EQ. 2) scal = SQRT(scal)
  diag(ii) = scal
END DO
RETURN
END PROCEDURE CSRGetRowNorms

!----------------------------------------------------------------------------
!                                                           CSRGetColumnNorms
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetColumnNorms
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: ncol
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

! the last column with an element can be larger than nrow
ncol = nrow
DO k = ia(1), ia(nrow + 1) - 1
  ncol = MAX(ncol, ja(k))
END DO
DO k = 1, ncol
  diag(k) = 0.0_DFP
END DO
DO ii = 1, nrow
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  DO k = k1, k2
    j = ja(k)
    ! update the norm of each column
    IF (nrm .EQ. 0) THEN
      diag(j) = MAX(diag(j), ABS(a(k)))
    ELSE IF (nrm .EQ. 1) THEN
      diag(j) = diag(j) + ABS(a(k))
    ELSE
      diag(j) = diag(j) + a(k)**2
    END IF
  END DO
END DO
IF (nrm .NE. 2) RETURN
DO k = 1, ncol
  diag(k) = SQRT(diag(k))
END DO
RETURN
END PROCEDURE CSRGetColumnNorms

!----------------------------------------------------------------------------
!                                                            CSRNormalizeRows
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRNormalizeRows
INTEGER(I4B) :: j

CALL CSRGetRowNorms(nrow, nrm, a, ia, diag)
ierr = 0
DO j = 1, nrow
  IF (diag(j) .EQ. 0.0_DFP) THEN
    ierr = j
    RETURN
  ELSE
    diag(j) = 1.0_DFP/diag(j)
  END IF
END DO
CALL CSRScaleRows(nrow, job, a, ja, ia, diag, b, jb, ib)
RETURN
END PROCEDURE CSRNormalizeRows

!----------------------------------------------------------------------------
!                                                         CSRNormalizeColumns
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRNormalizeColumns
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: ncol

! the last column with an element can be larger than nrow
ncol = nrow
DO k = ia(1), ia(nrow + 1) - 1
  ncol = MAX(ncol, ja(k))
END DO
CALL CSRGetColumnNorms(nrow, nrm, a, ja, ia, diag)
ierr = 0
DO j = 1, ncol
  IF (diag(j) .EQ. 0.0) THEN
    ierr = j
    RETURN
  ELSE
    diag(j) = 1.0_DFP/diag(j)
  END IF
END DO
CALL CSRScaleColumns(nrow, job, a, ja, ia, diag, b, jb, ib)
RETURN
END PROCEDURE CSRNormalizeColumns

!----------------------------------------------------------------------------
!                                                                 CSRAddBlock
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddBlock
LOGICAL(LGT) :: values
INTEGER(I4B) :: i
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: ka
INTEGER(I4B) :: kb
INTEGER(I4B) :: kc
INTEGER(I4B) :: kamax
INTEGER(I4B) :: kbmax

kamax = 0
values = (job .NE. 0)
ierr = 0
nrowc = MAX(nrowa, nrowb + ipos - 1)
ncolc = MAX(ncola, ncolb + jpos - 1)
kc = 1
kbmax = 0
ic(1) = kc
DO i = 1, nrowc
  IF (i .LE. nrowa) THEN
    ka = ia(i)
    kamax = ia(i + 1) - 1
  ELSE
    ka = ia(nrowa + 1)
  END IF
  IF ((i .GE. ipos) .AND. ((i - ipos) .LT. nrowb)) THEN
    kb = ib(i - ipos + 1)
    kbmax = ib(i - ipos + 2) - 1
  ELSE
    kb = ib(nrowb + 1)
  END IF
  ! a do-while type loop -- goes through all the elements in a row.
  repeat_from_20_1: DO
    CONTINUE
    IF (ka .LE. kamax) THEN
      j1 = ja(ka)
    ELSE
      j1 = ncolc + 1
    END IF
    IF (kb .LE. kbmax) THEN
      j2 = jb(kb) + jpos - 1
    ELSE
      j2 = ncolc + 1
    END IF
    ! if there are more elements to be added.
    IF ((ka .LE. kamax .OR. kb .LE. kbmax) .AND. (j1 .LE. ncolc .OR. &
      j2 .LE. ncolc)) THEN
      IF (kc .GT. nzmx) THEN
        ierr = i
        RETURN
      END IF
      ! three cases
      IF (j1 .EQ. j2) THEN
        IF (values) c(kc) = a(ka) + b(kb)
        jc(kc) = j1
        ka = ka + 1
        kb = kb + 1
        kc = kc + 1
      ELSE IF (j1 .LT. j2) THEN
        jc(kc) = j1
        IF (values) c(kc) = a(ka)
        ka = ka + 1
        kc = kc + 1
      ELSE IF (j1 .GT. j2) THEN
        jc(kc) = j2
        IF (values) c(kc) = b(kb)
        kb = kb + 1
        kc = kc + 1
      END IF
      CYCLE repeat_from_20_1
    END IF
    EXIT repeat_from_20_1
  END DO repeat_from_20_1
  ic(i + 1) = kc
END DO
RETURN
ierr = i
RETURN
END PROCEDURE CSRAddBlock

!----------------------------------------------------------------------------
!                                                            CSRGetUpperStart
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetUpperStart
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, n
  ju(i) = 0
  DO k = ia(i), ia(i + 1) - 1
    IF (ja(k) .GE. i) THEN
      ju(i) = k
      EXIT
    END IF
  END DO
END DO
RETURN
END PROCEDURE CSRGetUpperStart

!----------------------------------------------------------------------------
!                                                                  CSRGetRows
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetRows
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: ko
LOGICAL(LGT) :: values

values = (job .EQ. 1)
! copying
ko = 1
iao(1) = ko
DO j = i1, i2
  ! ii=iperm(j) is the index of old row to be copied.
  ii = iperm(j)
  DO k = ia(ii), ia(ii + 1) - 1
    jao(ko) = ja(k)
    IF (values) ao(ko) = a(k)
    ko = ko + 1
  END DO
  iao(j - i1 + 2) = ko
END DO
RETURN
END PROCEDURE CSRGetRows

!----------------------------------------------------------------------------
!                                                             CSRGetBlockRows
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetBlockRows
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jdiff

nr = 1
kvstr(1) = 1
DO i = 2, n
  jdiff = ia(i + 1) - ia(i)
  IF (jdiff .EQ. ia(i) - ia(i - 1)) THEN
    skip_to_299_1: BLOCK
      DO j = ia(i), ia(i + 1) - 1
        IF (ja(j) .NE. ja(j - jdiff)) THEN
          nr = nr + 1
          kvstr(nr) = i
          EXIT skip_to_299_1
        END IF
      END DO
    END BLOCK skip_to_299_1
    CONTINUE
  ELSE
    nr = nr + 1
    kvstr(nr) = i
  END IF
END DO
kvstr(nr + 1) = n + 1
RETURN
END PROCEDURE CSRGetBlockRows

!----------------------------------------------------------------------------
!                                                          CSRGetBlockColumns
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRGetBlockColumns
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: ncol

! use ncol to find maximum scalar column number
ncol = 0
! mark the beginning position of the blocks in iwk
DO i = 1, n
  IF (ia(i) .LT. ia(i + 1)) THEN
    j = ja(ia(i))
    iwk(j) = 1
    DO k = ia(i) + 1, ia(i + 1) - 1
      j = ja(k)
      IF (ja(k - 1) .NE. j - 1) THEN
        iwk(j) = 1
        iwk(ja(k - 1) + 1) = 1
      END IF
    END DO
    iwk(j + 1) = 1
    ncol = max0(ncol, j)
  END IF
END DO
nc = 1
kvstc(1) = 1
DO i = 2, ncol + 1
  IF (iwk(i) .NE. 0) THEN
    nc = nc + 1
    kvstc(nc) = i
    iwk(i) = 0
  END IF
END DO
iwk(1) = 0
nc = nc - 1
RETURN
END PROCEDURE CSRGetBlockColumns

!----------------------------------------------------------------------------
!                                                        MergeBlockPartitions
!----------------------------------------------------------------------------

MODULE PROCEDURE MergeBlockPartitions
INTEGER(I4B) :: i
INTEGER(I4B) :: j

IF (kvstr(nr + 1) .NE. kvstc(nc + 1)) RETURN
i = 1
j = 1
n = 1
repeat_from_200_1: DO
  IF (i .GT. nr + 1) THEN
    kvst(n) = kvstc(j)
    j = j + 1
  ELSE IF (j .GT. nc + 1) THEN
    kvst(n) = kvstr(i)
    i = i + 1
  ELSE IF (kvstc(j) .EQ. kvstr(i)) THEN
    kvst(n) = kvstc(j)
    j = j + 1
    i = i + 1
  ELSE IF (kvstc(j) .LT. kvstr(i)) THEN
    kvst(n) = kvstc(j)
    j = j + 1
  ELSE
    kvst(n) = kvstr(i)
    i = i + 1
  END IF
  n = n + 1
  IF (i .LE. nr + 1 .OR. j .LE. nc + 1) THEN
    CYCLE repeat_from_200_1
  END IF
  EXIT repeat_from_200_1
END DO repeat_from_200_1
n = n - 2
RETURN
END PROCEDURE MergeBlockPartitions

END SUBMODULE Methods

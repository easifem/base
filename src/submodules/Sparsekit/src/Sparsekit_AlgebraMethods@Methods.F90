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
! summary: Sums and products of sparse matrices
!
! The interfaces in `Sparsekit_AlgebraMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_AlgebraMethods`

SUBMODULE(Sparsekit_AlgebraMethods) Methods
USE Sparsekit_FormatsMethods, ONLY: COOToCSRInPlace
USE Sparsekit_FormatsMethods, ONLY: CSRToCOO
USE Sparsekit_FormatsMethods, ONLY: CSRRectToCSC
USE Sparsekit_UnaryMethods, ONLY: CSRGetDiagonalPositions
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                CSRAddScaled
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddScaled
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jpos
INTEGER(I4B) :: k
INTEGER(I4B) :: ka
INTEGER(I4B) :: kb
INTEGER(I4B) :: nlen

ierr = 0
nlen = 0
ic(1) = 1
DO j = 1, ncol
  iw(j) = 0
END DO
DO ii = 1, nrow
  ! copy row ii  to C
  DO ka = ia(ii), ia(ii + 1) - 1
    nlen = nlen + 1
    jcol = ja(ka)
    IF (nlen .GT. nzmax) THEN
      ierr = ii
      RETURN
    END IF
    jc(nlen) = jcol
    c(nlen) = a(ka)
    iw(jcol) = nlen
  END DO
  DO kb = ib(ii), ib(ii + 1) - 1
    jcol = jb(kb)
    jpos = iw(jcol)
    IF (jpos .EQ. 0) THEN
      nlen = nlen + 1
      IF (nlen .GT. nzmax) THEN
        ierr = ii
        RETURN
      END IF
      jc(nlen) = jcol
      c(nlen) = s*b(kb)
      iw(jcol) = nlen
    ELSE
      c(jpos) = c(jpos) + s*b(kb)
    END IF
  END DO
  DO k = ic(ii), nlen
    iw(jc(k)) = 0
  END DO
  ic(ii + 1) = nlen + 1
END DO
RETURN
ierr = ii
RETURN
END PROCEDURE CSRAddScaled

!----------------------------------------------------------------------------
!                                                                   CSRMatMul
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatMul
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jj
INTEGER(I4B) :: jpos
INTEGER(I4B) :: k
INTEGER(I4B) :: ka
INTEGER(I4B) :: kb
INTEGER(I4B) :: nlen
REAL(DFP) :: scal
LOGICAL(LGT) :: values

values = (job .NE. 0)
nlen = 0
ic(1) = 1
ierr = 0
! initialize array iw.
DO j = 1, ncol
  iw(j) = 0
END DO
DO ii = 1, nrow
  ! row i
  DO ka = ia(ii), ia(ii + 1) - 1
    IF (values) scal = a(ka)
    jj = ja(ka)
    DO kb = ib(jj), ib(jj + 1) - 1
      jcol = jb(kb)
      jpos = iw(jcol)
      IF (jpos .EQ. 0) THEN
        nlen = nlen + 1
        IF (nlen .GT. nzmax) THEN
          ierr = ii
          RETURN
        END IF
        jc(nlen) = jcol
        iw(jcol) = nlen
        IF (values) c(nlen) = scal*b(kb)
      ELSE
        IF (values) c(jpos) = c(jpos) + scal*b(kb)
      END IF
    END DO
  END DO
  DO k = ic(ii), nlen
    iw(jc(k)) = 0
  END DO
  ic(ii + 1) = nlen + 1
END DO
RETURN
END PROCEDURE CSRMatMul

!----------------------------------------------------------------------------
!                                                                      CSRAdd
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAdd
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jpos
INTEGER(I4B) :: k
INTEGER(I4B) :: ka
INTEGER(I4B) :: kb
INTEGER(I4B) :: nlen
LOGICAL(LGT) :: values

values = (job .NE. 0)
ierr = 0
nlen = 0
ic(1) = 1
DO j = 1, ncol
  iw(j) = 0
END DO
DO ii = 1, nrow
  ! row i
  DO ka = ia(ii), ia(ii + 1) - 1
    nlen = nlen + 1
    jcol = ja(ka)
    IF (nlen .GT. nzmax) THEN
      ierr = ii
      RETURN
    END IF
    jc(nlen) = jcol
    IF (values) c(nlen) = a(ka)
    iw(jcol) = nlen
  END DO
  DO kb = ib(ii), ib(ii + 1) - 1
    jcol = jb(kb)
    jpos = iw(jcol)
    IF (jpos .EQ. 0) THEN
      nlen = nlen + 1
      IF (nlen .GT. nzmax) THEN
        ierr = ii
        RETURN
      END IF
      jc(nlen) = jcol
      IF (values) c(nlen) = b(kb)
      iw(jcol) = nlen
    ELSE
      IF (values) c(jpos) = c(jpos) + b(kb)
    END IF
  END DO
  DO k = ic(ii), nlen
    iw(jc(k)) = 0
  END DO
  ic(ii + 1) = nlen + 1
END DO
RETURN
ierr = ii
RETURN
END PROCEDURE CSRAdd

!----------------------------------------------------------------------------
!                                                                CSRAddSorted
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddSorted
INTEGER(I4B) :: i
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: ka
INTEGER(I4B) :: kamax
INTEGER(I4B) :: kb
INTEGER(I4B) :: kbmax
INTEGER(I4B) :: kc
LOGICAL(LGT) :: values

values = (job .NE. 0)
ierr = 0
kc = 1
ic(1) = kc
DO i = 1, nrow
  ka = ia(i)
  kb = ib(i)
  kamax = ia(i + 1) - 1
  kbmax = ib(i + 1) - 1
  repeat_from_5_1: DO
    IF (ka .GT. kamax .AND. kb .GT. kbmax) EXIT repeat_from_5_1
    IF (ka .LE. kamax) THEN
      j1 = ja(ka)
    ELSE
      j1 = ncol + 1
    END IF
    IF (kb .LE. kbmax) THEN
      j2 = jb(kb)
    ELSE
      j2 = ncol + 1
    END IF
    ! three cases
    IF (kc .GT. nzmax) THEN
      ierr = i
      RETURN
    END IF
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
  END DO repeat_from_5_1
  ic(i + 1) = kc
END DO
RETURN
ierr = i
RETURN
END PROCEDURE CSRAddSorted

!----------------------------------------------------------------------------
!                                                          CSRAddScaledSorted
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddScaledSorted
INTEGER(I4B) :: i
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: ka
INTEGER(I4B) :: kamax
INTEGER(I4B) :: kb
INTEGER(I4B) :: kbmax
INTEGER(I4B) :: kc

ierr = 0
kc = 1
ic(1) = kc
! the following loop does a merge of two sparse rows + adds  them.
DO i = 1, nrow
  ka = ia(i)
  kb = ib(i)
  kamax = ia(i + 1) - 1
  kbmax = ib(i + 1) - 1
  repeat_from_5_1: DO
    CONTINUE
    ! this is a while  -- do loop
    IF (ka .LE. kamax .OR. kb .LE. kbmax) THEN
      IF (kc .GT. nzmax) THEN
        ierr = i
        RETURN
      END IF
      IF (ka .LE. kamax) THEN
        j1 = ja(ka)
      ELSE
        ! take j1 large enough  that always j2 .lt. j1
        j1 = ncol + 1
      END IF
      IF (kb .LE. kbmax) THEN
        j2 = jb(kb)
      ELSE
        ! similarly take j2 large enough  that always j1 .lt. j2
        j2 = ncol + 1
      END IF
      ! three cases
      IF (j1 .EQ. j2) THEN
        c(kc) = a(ka) + s*b(kb)
        jc(kc) = j1
        ka = ka + 1
        kb = kb + 1
        kc = kc + 1
      ELSE IF (j1 .LT. j2) THEN
        jc(kc) = j1
        c(kc) = a(ka)
        ka = ka + 1
        kc = kc + 1
      ELSE IF (j1 .GT. j2) THEN
        jc(kc) = j2
        c(kc) = s*b(kb)
        kb = kb + 1
        kc = kc + 1
      END IF
      CYCLE repeat_from_5_1
    ! end while loop
    END IF
    EXIT repeat_from_5_1
  END DO repeat_from_5_1
  ic(i + 1) = kc
END DO
RETURN
ierr = i
RETURN
END PROCEDURE CSRAddScaledSorted

!----------------------------------------------------------------------------
!                                                             CSRAddTranspose
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddTranspose
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jpos
INTEGER(I4B) :: k
INTEGER(I4B) :: ka
INTEGER(I4B) :: nlen
INTEGER(I4B) :: ljob
INTEGER(I4B) :: nnza
INTEGER(I4B) :: nnzb
INTEGER(I4B), ALLOCATABLE :: rowPtr(:)
! rowPtr: start of each row of TRANSPOSE(B). It is not kept in ic, because
! ic receives the row numbers of the added elements.
LOGICAL(LGT) :: values

values = (job .NE. 0)
ierr = 0
DO j = 1, ncol
  iw(j) = 0
END DO
nnza = ia(nrow + 1) - 1
nnzb = ib(ncol + 1) - 1
nlen = nnzb
IF (nzmax .LT. nnzb .OR. nzmax .LT. nnza) THEN
  ierr = -1
  RETURN
END IF
! transpose matrix b into c
ljob = 0
IF (values) ljob = 1
ipos = 1
ALLOCATE (rowPtr(nrow + 1))
CALL CSRRectToCSC(ncol, nrow, ljob, ipos, b, jb, ib, c, jc, rowPtr)
IF (job .EQ. -1) THEN
  DO k = 1, nlen
    c(k) = -c(k)
  END DO
END IF
! main loop
DO ii = 1, nrow
  DO k = rowPtr(ii), rowPtr(ii + 1) - 1
    iw(jc(k)) = k
  END DO
  DO ka = ia(ii), ia(ii + 1) - 1
    jcol = ja(ka)
    jpos = iw(jcol)
    IF (jpos .EQ. 0) THEN
      ! if fill-in append in coordinate format to matrix.
      nlen = nlen + 1
      IF (nlen .GT. nzmax) THEN
        ierr = ii
        RETURN
      END IF
      jc(nlen) = jcol
      ic(nlen) = ii
      IF (values) c(nlen) = a(ka)
    ELSE
      ! else do addition.
      IF (values) c(jpos) = c(jpos) + a(ka)
    END IF
  END DO
  DO k = rowPtr(ii), rowPtr(ii + 1) - 1
    iw(jc(k)) = 0
  END DO
END DO
IF (nlen .EQ. 0) THEN
  DO i = 1, nrow + 1
    ic(i) = 1
  END DO
  RETURN
END IF
! convert first part of matrix (without fill-ins) into coo format
ljob = 2
IF (values) ljob = 3
CALL CSRToCOO(nrow, ljob, nnzb, c, jc, rowPtr, nnzb, c, ic, jc, ierr)
! convert the whole thing back to csr format.
ljob = 0
IF (values) ljob = 1
CALL COOToCSRInPlace(nrow, nlen, ljob, c, jc, ic, iw)
RETURN
ierr = ii
RETURN
END PROCEDURE CSRAddTranspose

!----------------------------------------------------------------------------
!                                                       CSRAddScaledTranspose
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddScaledTranspose
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jpos
INTEGER(I4B) :: k
INTEGER(I4B) :: ka
INTEGER(I4B) :: nlen
INTEGER(I4B) :: ljob
INTEGER(I4B) :: nnza
INTEGER(I4B) :: nnzb
INTEGER(I4B), ALLOCATABLE :: rowPtr(:)
! rowPtr: start of each row of TRANSPOSE(B). It is not kept in ic, because
! ic receives the row numbers of the added elements.

ierr = 0
DO j = 1, ncol
  iw(j) = 0
END DO
nnza = ia(nrow + 1) - 1
nnzb = ib(ncol + 1) - 1
nlen = nnzb
IF (nzmax .LT. nnzb .OR. nzmax .LT. nnza) THEN
  ierr = -1
  RETURN
END IF
! transpose matrix b into c
ljob = 1
ipos = 1
ALLOCATE (rowPtr(nrow + 1))
CALL CSRRectToCSC(ncol, nrow, ljob, ipos, b, jb, ib, c, jc, rowPtr)
DO k = 1, nlen
  c(k) = c(k)*s
END DO
! main loop. add rows from ii = 1 to nrow.
DO ii = 1, nrow
  ! iw is used as a system to recognize whether there
  ! was a nonzero element in c.
  DO k = rowPtr(ii), rowPtr(ii + 1) - 1
    iw(jc(k)) = k
  END DO
  DO ka = ia(ii), ia(ii + 1) - 1
    jcol = ja(ka)
    jpos = iw(jcol)
    IF (jpos .EQ. 0) THEN
      ! if fill-in append in coordinate format to matrix.
      nlen = nlen + 1
      IF (nlen .GT. nzmax) THEN
        ierr = ii
        RETURN
      END IF
      jc(nlen) = jcol
      ic(nlen) = ii
      c(nlen) = a(ka)
    ELSE
      ! else do addition.
      c(jpos) = c(jpos) + a(ka)
    END IF
  END DO
  DO k = rowPtr(ii), rowPtr(ii + 1) - 1
    iw(jc(k)) = 0
  END DO
END DO
IF (nlen .EQ. 0) THEN
  DO i = 1, nrow + 1
    ic(i) = 1
  END DO
  RETURN
END IF
! convert first part of matrix (without fill-ins) into coo format
ljob = 3
CALL CSRToCOO(nrow, ljob, nnzb, c, jc, rowPtr, nnzb, c, ic, jc, ierr)
! convert the whole thing back to csr format.
ljob = 1
CALL COOToCSRInPlace(nrow, nlen, ljob, c, jc, ic, iw)
RETURN
ierr = ii
RETURN
END PROCEDURE CSRAddScaledTranspose

!----------------------------------------------------------------------------
!                                                                CSRScaleRows
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRScaleRows
INTEGER(I4B) :: ii
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
REAL(DFP) :: scal

DO ii = 1, nrow
  ! normalize each row
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  scal = diag(ii)
  DO k = k1, k2
    b(k) = a(k)*scal
  END DO
END DO
IF (job .EQ. 0) RETURN
DO ii = 1, nrow + 1
  ib(ii) = ia(ii)
END DO
DO k = ia(1), ia(nrow + 1) - 1
  jb(k) = ja(k)
END DO
RETURN
END PROCEDURE CSRScaleRows

!----------------------------------------------------------------------------
!                                                             CSRScaleColumns
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRScaleColumns
INTEGER(I4B) :: ii
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

DO ii = 1, nrow
  ! scale each element
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  DO k = k1, k2
    b(k) = a(k)*diag(ja(k))
  END DO
END DO
IF (job .EQ. 0) RETURN
DO ii = 1, nrow + 1
  ib(ii) = ia(ii)
END DO
DO k = ia(1), ia(nrow + 1) - 1
  jb(k) = ja(k)
END DO
RETURN
END PROCEDURE CSRScaleColumns

!----------------------------------------------------------------------------
!                                                            CSRShiftDiagonal
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRShiftDiagonal
INTEGER(I4B) :: icount
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: ko
LOGICAL(LGT) :: test

CALL CSRGetDiagonalPositions(nrow, ja, ia, iw)
icount = 0
DO j = 1, nrow
  IF (iw(j) .EQ. 0) THEN
    icount = icount + 1
  ELSE
    a(iw(j)) = a(iw(j)) + scal
  END IF
END DO
! if no diagonal elements to insert in data structure return.
IF (icount .EQ. 0) RETURN
! shift the nonzero elements if needed, to allow for created
! diagonal elements.
ko = ia(nrow + 1) + icount
! copy rows backward
DO ii = nrow, 1, -1
  ! go through  row ii
  k1 = ia(ii)
  k2 = ia(ii + 1) - 1
  ia(ii + 1) = ko
  test = (iw(ii) .EQ. 0)
  DO k = k2, k1, -1
    j = ja(k)
    IF (test .AND. (j .LT. ii)) THEN
      test = .FALSE.
      ko = ko - 1
      a(ko) = scal
      ja(ko) = ii
      iw(ii) = ko
    END IF
    ko = ko - 1
    IF (k .EQ. iw(ii)) iw(ii) = ko
    a(ko) = a(k)
    ja(ko) = j
  END DO
  ! diagonal element has not been added yet.
  IF (test) THEN
    ko = ko - 1
    a(ko) = scal
    ja(ko) = ii
    iw(ii) = ko
  END IF
END DO
ia(1) = ko
RETURN
END PROCEDURE CSRShiftDiagonal

!----------------------------------------------------------------------------
!                                                              CSRAddDiagonal
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRAddDiagonal
INTEGER(I4B) :: icount
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2
INTEGER(I4B) :: ko
INTEGER(I4B) :: nnz
LOGICAL(LGT) :: test

! copy integer arrays into b's data structure if required
IF (job .NE. 0) THEN
  nnz = ia(nrow + 1) - 1
  DO k = 1, nnz
    jb(k) = ja(k)
    b(k) = a(k)
  END DO
  DO k = 1, nrow + 1
    ib(k) = ia(k)
  END DO
END IF
! get positions of diagonal elements in data structure.
CALL CSRGetDiagonalPositions(nrow, ja, ia, iw)
! count number of holes in diagonal and add diag(*) elements to
! valid diagonal entries.
icount = 0
DO j = 1, nrow
  IF (iw(j) .EQ. 0) THEN
    icount = icount + 1
  ELSE
    b(iw(j)) = a(iw(j)) + diag(j)
  END IF
END DO
! if no diagonal elements to insert return
IF (icount .EQ. 0) RETURN
! shift the nonzero elements if needed, to allow for created
! diagonal elements.
ko = ib(nrow + 1) + icount
! copy rows backward
DO ii = nrow, 1, -1
  ! go through  row ii
  k1 = ib(ii)
  k2 = ib(ii + 1) - 1
  ib(ii + 1) = ko
  test = (iw(ii) .EQ. 0)
  DO k = k2, k1, -1
    j = jb(k)
    IF (test .AND. (j .LT. ii)) THEN
      test = .FALSE.
      ko = ko - 1
      b(ko) = diag(ii)
      jb(ko) = ii
      iw(ii) = ko
    END IF
    ko = ko - 1
    IF (k .EQ. iw(ii)) iw(ii) = ko
    b(ko) = b(k)
    jb(ko) = j
  END DO
  ! diagonal element has not been added yet.
  IF (test) THEN
    ko = ko - 1
    b(ko) = diag(ii)
    jb(ko) = ii
    iw(ii) = ko
  END IF
END DO
ib(1) = ko
RETURN
END PROCEDURE CSRAddDiagonal

END SUBMODULE Methods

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
! summary: Convert sparse matrices between storage formats
!
! The interfaces in `Sparsekit_FormatsMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_FormatsMethods`

SUBMODULE(Sparsekit_FormatsMethods) Methods
USE Display_Method, ONLY: Display
USE Sparsekit_UnaryMethods, ONLY: CSRSort
USE Sparsekit_UnaryMethods, ONLY: CSRGetBlockColumns
USE Sparsekit_UnaryMethods, ONLY: CSRGetBlockRows
USE Sparsekit_UnaryMethods, ONLY: CSRGetLowerUpperBandwidth
USE Sparsekit_UnaryMethods, ONLY: CSRGetDiagonalInfo
USE Sparsekit_UnaryMethods, ONLY: MergeBlockPartitions
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                  CSRToDense
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToDense
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k

ierr = 0
DO i = 1, nrow
  DO j = 1, ncol
    dns(i, j) = 0.0_DFP
  END DO
END DO
DO i = 1, nrow
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (j .GT. ncol) THEN
      ierr = i
      RETURN
    END IF
    dns(i, j) = a(k)
  END DO
END DO
RETURN
END PROCEDURE CSRToDense

!----------------------------------------------------------------------------
!                                                                  DenseToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE DenseToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: next

ierr = 0
next = 1
ia(1) = 1
DO i = 1, nrow
  DO j = 1, ncol
    skip_to_3_1: BLOCK
      IF (dns(i, j) .EQ. 0.0_DFP) THEN
        EXIT skip_to_3_1
      END IF
      IF (next .GT. nzmax) THEN
        ierr = i
        RETURN
      END IF
      ja(next) = j
      a(next) = dns(i, j)
      next = next + 1
    END BLOCK skip_to_3_1
    CONTINUE
  END DO
  ia(i + 1) = next
END DO
RETURN
END PROCEDURE DenseToCSR

!----------------------------------------------------------------------------
!                                                                    COOToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE COOToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: iad
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k0
REAL(DFP) :: x

DO k = 1, nrow + 1
  iao(k) = 0
END DO
! determine row-lengths.
DO k = 1, nnz
  iao(ir(k)) = iao(ir(k)) + 1
END DO
! starting position of each row..
k = 1
DO j = 1, nrow + 1
  k0 = iao(j)
  iao(j) = k
  k = k + k0
END DO
! go through the structure  once more. Fill in output matrix.
DO k = 1, nnz
  i = ir(k)
  j = jc(k)
  x = a(k)
  iad = iao(i)
  ao(iad) = x
  jao(iad) = j
  iao(i) = iad + 1
END DO
! shift back iao
DO j = nrow, 1, -1
  iao(j + 1) = iao(j)
END DO
iao(1) = 1
RETURN
END PROCEDURE COOToCSR

!----------------------------------------------------------------------------
!                                                             COOToCSRInPlace
!----------------------------------------------------------------------------

MODULE PROCEDURE COOToCSRInPlace
INTEGER(I4B) :: i
INTEGER(I4B) :: inext
INTEGER(I4B) :: init
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: jnext
INTEGER(I4B) :: k
REAL(DFP) :: t
REAL(DFP) :: tnext
LOGICAL(LGT) :: values

t = 0.0
tnext = 0.0
values = (job .EQ. 1)
! without nonzeros, every row is empty
IF (nnz .LE. 0) THEN
  DO i = 1, n + 1
    ia(i) = 1
  END DO
  RETURN
END IF
! find pointer array for resulting matrix.
DO i = 1, n + 1
  iwk(i) = 0
END DO
DO k = 1, nnz
  i = ia(k)
  iwk(i + 1) = iwk(i + 1) + 1
END DO
iwk(1) = 1
DO i = 2, n
  iwk(i) = iwk(i - 1) + iwk(i)
END DO
! loop for a cycle in chasing process.
init = 1
k = 0
chase_cycles: DO
  IF (values) t = a(init)
  i = ia(init)
  j = ja(init)
  ia(init) = -1
  DO
    k = k + 1
    ipos = iwk(i)
    IF (values) tnext = a(ipos)
    inext = ia(ipos)
    jnext = ja(ipos)
    IF (values) a(ipos) = t
    ja(ipos) = j
    iwk(i) = ipos + 1
    IF (ia(ipos) .LT. 0) EXIT
    t = tnext
    i = inext
    j = jnext
    ia(ipos) = -1
    IF (k .GE. nnz) EXIT chase_cycles
  END DO
  DO
    init = init + 1
    IF (init .GT. nnz) EXIT chase_cycles
    IF (ia(init) .GE. 0) EXIT
  END DO
END DO chase_cycles
DO i = 1, n
  ia(i + 1) = iwk(i)
END DO
ia(1) = 1
RETURN
END PROCEDURE COOToCSRInPlace

!----------------------------------------------------------------------------
!                                                                    CSRToCOO
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToCOO
INTEGER(I4B) :: i
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

ierr = 0
nnz = ia(nrow + 1) - 1
IF (nnz .GT. nzmax) THEN
  ierr = 1
  RETURN
END IF
skip_to_3_3: BLOCK
  skip_to_2_2: BLOCK
    skip_to_1_1: BLOCK
      SELECT CASE (job)
      CASE (1)
        EXIT skip_to_3_3
      CASE (2)
        EXIT skip_to_2_2
      CASE (3)
        EXIT skip_to_1_1
      END SELECT
    END BLOCK skip_to_1_1
    DO k = 1, nnz
      ao(k) = a(k)
    END DO
  END BLOCK skip_to_2_2
  DO k = 1, nnz
    jc(k) = ja(k)
  END DO
! copy backward to allow for in-place processing.
END BLOCK skip_to_3_3
DO i = nrow, 1, -1
  k1 = ia(i + 1) - 1
  k2 = ia(i)
  DO k = k1, k2, -1
    ir(k) = i
  END DO
END DO
RETURN
END PROCEDURE CSRToCOO

!----------------------------------------------------------------------------
!                                                                    CSRToSSR
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToSSR
INTEGER(I4B) :: i
INTEGER(I4B) :: k
INTEGER(I4B) :: kdiag
INTEGER(I4B) :: ko
INTEGER(I4B) :: kold
REAL(DFP) :: t

ierr = 0
ko = 0
DO i = 1, nrow
  kold = ko
  kdiag = 0
  DO k = ia(i), ia(i + 1) - 1
    skip_to_71_1: BLOCK
      IF (ja(k) .GT. i) THEN
        EXIT skip_to_71_1
      END IF
      ko = ko + 1
      IF (ko .GT. nzmax) THEN
        ierr = i
        RETURN
      END IF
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
iao(nrow + 1) = ko + 1
RETURN
END PROCEDURE CSRToSSR

!----------------------------------------------------------------------------
!                                                                    SSRToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE SSRToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: kfirst
INTEGER(I4B) :: klast
INTEGER(I4B) :: ko
INTEGER(I4B) :: kosav
INTEGER(I4B) :: nnz
REAL(DFP) :: tmp

ierr = 0
DO i = 1, nrow
  indu(i) = 0
  iwk(i) = 0
END DO
iwk(nrow + 1) = 0
! .. compute number of elements in each row of (A'-D)
! put result in iwk(i+1)  for row i.
DO i = 1, nrow
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (j .NE. i) iwk(j + 1) = iwk(j + 1) + 1
  END DO
END DO
! .. find addresses of first elements of ouput matrix. result in iwk
iwk(1) = 1
DO i = 1, nrow
  indu(i) = iwk(i) + ia(i + 1) - ia(i)
  iwk(i + 1) = iwk(i + 1) + indu(i)
  indu(i) = indu(i) - 1
END DO
! .....Have we been given enough storage in ao, jao ?
nnz = iwk(nrow + 1) - 1
IF (nnz .GT. nzmax) THEN
  ierr = nnz
  RETURN
END IF
! .. copy the existing matrix (backwards).
kosav = iwk(nrow + 1)
DO i = nrow, 1, -1
  klast = ia(i + 1) - 1
  kfirst = ia(i)
  iao(i + 1) = kosav
  kosav = iwk(i)
  ko = iwk(i) - kfirst
  iwk(i) = ko + klast + 1
  DO k = klast, kfirst, -1
    IF (value2 .NE. 0) ao(k + ko) = a(k)
    jao(k + ko) = ja(k)
  END DO
END DO
iao(1) = 1
! now copy (A'-D). Go through the structure of ao, jao, iao
! that has already been copied. iwk(i) is the address
! of the next free location in row i for ao, jao.
DO i = 1, nrow
  DO k = iao(i), indu(i)
    j = jao(k)
    IF (j .NE. i) THEN
      ipos = iwk(j)
      IF (value2 .NE. 0) ao(ipos) = ao(k)
      jao(ipos) = i
      iwk(j) = ipos + 1
    END IF
  END DO
END DO
IF (job .LE. 0) RETURN
! .. eliminate duplicate entries
! array INDU is used as marker for existing indices, it is also the
! location of the entry.
! IWK is used to stored the old IAO array.
! matrix is copied to squeeze out the space taken by the duplicated
! entries.
DO i = 1, nrow
  indu(i) = 0
  iwk(i) = iao(i)
END DO
iwk(nrow + 1) = iao(nrow + 1)
k = 1
DO i = 1, nrow
  iao(i) = k
  ipos = iwk(i)
  klast = iwk(i + 1)
  repeat_from_100_1: DO
    IF (ipos .LT. klast) THEN
      j = jao(ipos)
      IF (indu(j) .EQ. 0) THEN
        ! .. new entry ..
        IF (value2 .NE. 0) THEN
          IF (ao(ipos) .NE. 0.0_DFP) THEN
            indu(j) = k
            jao(k) = jao(ipos)
            ao(k) = ao(ipos)
            k = k + 1
          END IF
        ELSE
          indu(j) = k
          jao(k) = jao(ipos)
          k = k + 1
        END IF
      ELSE IF (value2 .NE. 0) THEN
        ! .. duplicate entry ..
        ao(indu(j)) = ao(indu(j)) + ao(ipos)
      END IF
      ipos = ipos + 1
      CYCLE repeat_from_100_1
    END IF
    EXIT repeat_from_100_1
  END DO repeat_from_100_1
  ! .. remove marks before working on the next row ..
  DO ipos = iao(i), k - 1
    indu(jao(ipos)) = 0
  END DO
END DO
iao(nrow + 1) = k
IF (job .LE. 1) RETURN
! .. partial ordering ..
! split the matrix into strict upper/lower triangular
! parts, INDU points to the the beginning of the strict upper part.
DO i = 1, nrow
  klast = iao(i + 1) - 1
  kfirst = iao(i)
  ! an empty row has no upper part
  IF (klast .LT. kfirst) THEN
    indu(i) = kfirst
    CYCLE
  END IF
  repeat_from_130_2: DO
    IF (klast .GT. kfirst) THEN
      IF (jao(klast) .LT. i .AND. jao(kfirst) .GE. i) THEN
        ! .. swap klast with kfirst ..
        j = jao(klast)
        jao(klast) = jao(kfirst)
        jao(kfirst) = j
        IF (value2 .NE. 0) THEN
          tmp = ao(klast)
          ao(klast) = ao(kfirst)
          ao(kfirst) = tmp
        END IF
      END IF
      IF (jao(klast) .GE. i) klast = klast - 1
      IF (jao(kfirst) .LT. i) kfirst = kfirst + 1
      CYCLE repeat_from_130_2
    END IF
    EXIT repeat_from_130_2
  END DO repeat_from_130_2
  IF (jao(klast) .LT. i) THEN
    indu(i) = klast + 1
  ELSE
    indu(i) = klast
  END IF
END DO
IF (job .LE. 2) RETURN
! .. order the entries according to column indices
! bubble-sort is used
DO i = 1, nrow
  DO ipos = iao(i), indu(i) - 1
    DO j = indu(i) - 1, ipos + 1, -1
      k = j - 1
      IF (jao(k) .GT. jao(j)) THEN
        ko = jao(k)
        jao(k) = jao(j)
        jao(j) = ko
        IF (value2 .NE. 0) THEN
          tmp = ao(k)
          ao(k) = ao(j)
          ao(j) = tmp
        END IF
      END IF
    END DO
  END DO
  DO ipos = indu(i), iao(i + 1) - 1
    DO j = iao(i + 1) - 1, ipos + 1, -1
      k = j - 1
      IF (jao(k) .GT. jao(j)) THEN
        ko = jao(k)
        jao(k) = jao(j)
        jao(j) = ko
        IF (value2 .NE. 0) THEN
          tmp = ao(k)
          ao(k) = ao(j)
          ao(j) = tmp
        END IF
      END IF
    END DO
  END DO
END DO
RETURN
END PROCEDURE SSRToCSR

!----------------------------------------------------------------------------
!                                                               SSRToCSRBasic
!----------------------------------------------------------------------------

MODULE PROCEDURE SSRToCSRBasic
INTEGER(I4B) :: i
INTEGER(I4B) :: ipos
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: kfirst
INTEGER(I4B) :: klast
INTEGER(I4B) :: ko
INTEGER(I4B) :: kosav
INTEGER(I4B) :: lenrow
INTEGER(I4B) :: nnz

ierr = 0
DO i = 1, nrow + 1
  indu(i) = 0
END DO
! compute  number of elements in each row of strict upper part.
! put result in indu(i+1)  for row i.
DO i = 1, nrow
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (j .LT. i) indu(j + 1) = indu(j + 1) + 1
  END DO
END DO
! find addresses of first elements of ouput matrix. result in indu
indu(1) = 1
DO i = 1, nrow
  lenrow = ia(i + 1) - ia(i)
  indu(i + 1) = indu(i) + indu(i + 1) + lenrow
END DO
! enough storage in a, ja ?
nnz = indu(nrow + 1) - 1
IF (nnz .GT. nzmax) THEN
  ierr = nnz
  RETURN
END IF
! now copy lower part (backwards).
kosav = indu(nrow + 1)
DO i = nrow, 1, -1
  klast = ia(i + 1) - 1
  kfirst = ia(i)
  iao(i + 1) = kosav
  ko = indu(i)
  kosav = ko
  DO k = kfirst, klast
    ao(ko) = a(k)
    jao(ko) = ja(k)
    ko = ko + 1
  END DO
  indu(i) = ko
END DO
iao(1) = 1
! now copy upper part. Go through the structure of ao, jao, iao
! that has already been copied (lower part). indu(i) is the address
! of the next free location in row i for ao, jao.
DO i = 1, nrow
  ! the copied part of row i ends at indu(i) - 1, because only later rows
  ! add elements to it
  DO k = iao(i), indu(i) - 1
    j = jao(k)
    IF (j .LT. i) THEN
      ipos = indu(j)
      ao(ipos) = ao(k)
      jao(ipos) = i
      indu(j) = ipos + 1
    END IF
  END DO
END DO
RETURN
END PROCEDURE SSRToCSRBasic

!----------------------------------------------------------------------------
!                                                                    CSRToELL
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToELL
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: k2

! first determine the length of each row of lower-part-of(A)
ierr = 0
ndiag = 0
DO i = 1, nrow
  k = ia(i + 1) - ia(i)
  ndiag = max0(ndiag, k)
END DO
! check whether sufficient columns are available.
IF (ndiag .GT. maxcol) THEN
  ierr = 1
  RETURN
END IF
! fill coef with zero elements and jcoef with row numbers.
DO j = 1, ndiag
  DO i = 1, nrow
    coef(i, j) = 0.0_DFP
    jcoef(i, j) = i
  END DO
END DO
! copy elements row by row.
DO i = 1, nrow
  k1 = ia(i)
  k2 = ia(i + 1) - 1
  DO k = k1, k2
    coef(i, k - k1 + 1) = a(k)
    jcoef(i, k - k1 + 1) = ja(k)
  END DO
END DO
RETURN
END PROCEDURE CSRToELL

!----------------------------------------------------------------------------
!                                                                    ELLToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE ELLToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: k
INTEGER(I4B) :: kpos

ierr = 0
! copy elements row by row.
kpos = 1
ia(1) = kpos
DO i = 1, nrow
  DO k = 1, ndiag
    IF (coef(i, k) .NE. 0.0_DFP) THEN
      IF (kpos .GT. nzmax) THEN
        ierr = kpos
        RETURN
      END IF
      a(kpos) = coef(i, k)
      ja(kpos) = jcoef(i, k)
      kpos = kpos + 1
    END IF
  END DO
  ia(i + 1) = kpos
END DO
RETURN
END PROCEDURE ELLToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToMSR
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToMSR
INTEGER(I4B) :: i
INTEGER(I4B) :: icount
INTEGER(I4B) :: ii
INTEGER(I4B) :: iptr
INTEGER(I4B) :: j
INTEGER(I4B) :: k

icount = 0
! store away diagonal elements and count nonzero diagonal elements.
DO i = 1, n
  wk(i) = 0.0_DFP
  iwk(i + 1) = ia(i + 1) - ia(i)
  DO k = ia(i), ia(i + 1) - 1
    IF (ja(k) .EQ. i) THEN
      wk(i) = a(k)
      icount = icount + 1
      iwk(i + 1) = iwk(i + 1) - 1
    END IF
  END DO
END DO
! compute total length
iptr = n + ia(n + 1) - icount
! copy backwards (to avoid collisions)
DO ii = n, 1, -1
  DO k = ia(ii + 1) - 1, ia(ii), -1
    j = ja(k)
    IF (j .NE. ii) THEN
      ao(iptr) = a(k)
      jao(iptr) = j
      iptr = iptr - 1
    END IF
  END DO
END DO
! compute pointer values and copy wk(*)
jao(1) = n + 2
DO i = 1, n
  ao(i) = wk(i)
  jao(i + 1) = jao(i) + iwk(i + 1)
END DO
RETURN
END PROCEDURE CSRToMSR

!----------------------------------------------------------------------------
!                                                                    MSRToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: idiag
INTEGER(I4B) :: ii
INTEGER(I4B) :: iptr
INTEGER(I4B) :: j
INTEGER(I4B) :: k
LOGICAL(LGT) :: added

DO i = 1, n
  wk(i) = a(i)
  iwk(i) = ja(i)
END DO
iwk(n + 1) = ja(n + 1)
iao(1) = 1
iptr = 1
DO ii = 1, n
  added = .FALSE.
  idiag = iptr + (iwk(ii + 1) - iwk(ii))
  DO k = iwk(ii), iwk(ii + 1) - 1
    j = ja(k)
    IF (j .LT. ii) THEN
      ao(iptr) = a(k)
      jao(iptr) = j
      iptr = iptr + 1
    ELSE IF (added) THEN
      ao(iptr) = a(k)
      jao(iptr) = j
      iptr = iptr + 1
    ELSE
      ! add diag element - only reserve a position for it.
      idiag = iptr
      iptr = iptr + 1
      added = .TRUE.
      ! then other element
      ao(iptr) = a(k)
      jao(iptr) = j
      iptr = iptr + 1
    END IF
  END DO
  ao(idiag) = wk(ii)
  jao(idiag) = ii
  IF (.NOT. added) iptr = iptr + 1
  iao(ii + 1) = iptr
END DO
RETURN
END PROCEDURE MSRToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToCSC
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToCSC

CALL CSRRectToCSC(n, n, job, ipos, a, ja, ia, ao, jao, iao)
END PROCEDURE CSRToCSC

!----------------------------------------------------------------------------
!                                                                CSRRectToCSC
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRRectToCSC
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: next

! compute lengths of rows of transp(A)
DO i = 1, n2 + 1
  iao(i) = 0
END DO
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k) + 1
    iao(j) = iao(j) + 1
  END DO
END DO
! compute pointers from lengths
iao(1) = ipos
DO i = 1, n2
  iao(i + 1) = iao(i) + iao(i + 1)
END DO
! now do the actual copying
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    next = iao(j)
    IF (job .EQ. 1) ao(next) = a(k)
    jao(next) = i
    iao(j) = next + 1
  END DO
END DO
! reshift iao and leave
DO i = n2, 1, -1
  iao(i + 1) = iao(i)
END DO
iao(1) = ipos
END PROCEDURE CSRRectToCSC

!----------------------------------------------------------------------------
!                                                                    CSRToLNK
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToLNK
INTEGER(I4B) :: iend
INTEGER(I4B) :: istart
INTEGER(I4B) :: i
INTEGER(I4B) :: k

! loop through all rows
DO i = 1, n
  istart = ia(i)
  iend = ia(i + 1) - 1
  IF (iend .GE. istart) THEN
    DO k = istart, iend - 1
      link(k) = k + 1
    END DO
    link(iend) = 0
  ELSE
    ia(i) = 0
  END IF
END DO
RETURN
END PROCEDURE CSRToLNK

!----------------------------------------------------------------------------
!                                                                    LNKToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE LNKToCSR
INTEGER(I4B) :: irow
INTEGER(I4B) :: ipos
INTEGER(I4B) :: next

ipos = 1
iao(1) = ipos
! loop through all rows
DO irow = 1, n
  ! unroll i-th row.
  next = istart(irow)
  skip_to_99_2: BLOCK
    repeat_from_10_1: DO
      IF (next .EQ. 0) THEN
        EXIT skip_to_99_2
      END IF
      jao(ipos) = jcol(next)
      ao(ipos) = a(next)
      ipos = ipos + 1
      next = link(next)
      CYCLE repeat_from_10_1
      EXIT repeat_from_10_1
    END DO repeat_from_10_1
  END BLOCK skip_to_99_2
  iao(irow + 1) = ipos
END DO
RETURN
END PROCEDURE LNKToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToDIA
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToDIA
INTEGER(I4B) :: i
INTEGER(I4B) :: idum
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jmax
INTEGER(I4B) :: job1
INTEGER(I4B) :: job2
INTEGER(I4B) :: k
INTEGER(I4B) :: ko
INTEGER(I4B) :: l
INTEGER(I4B) :: n2

job1 = job/10
job2 = job - job1*10
skip_to_50_7: BLOCK
  IF (job1 .EQ. 0) THEN
    EXIT skip_to_50_7
  END IF
  n2 = n + n - 1
  CALL CSRGetDiagonalInfo(n, ja, ia, ind, idum)
  ! determine diagonals to  accept.
  ii = 0
  repeat_from_4_4: DO
    ii = ii + 1
    jmax = 0
    DO k = 1, n2
      j = ind(k)
      skip_to_41_1: BLOCK
        IF (j .LE. jmax) THEN
          EXIT skip_to_41_1
        END IF
        i = k
        jmax = j
      END BLOCK skip_to_41_1
      CONTINUE
    END DO
    skip_to_42_3: BLOCK
      IF (jmax .LE. 0) THEN
        ii = ii - 1
        EXIT skip_to_42_3
      END IF
      ioff(ii) = i - n
      ind(i) = -jmax
      IF (ii .LT. idiag) THEN
        CYCLE repeat_from_4_4
      END IF
    END BLOCK skip_to_42_3
    EXIT repeat_from_4_4
  END DO repeat_from_4_4
  idiag = ii
! initialize diago to zero
END BLOCK skip_to_50_7
CONTINUE
DO j = 1, idiag
  DO i = 1, n
    diag(i, j) = 0.0_DFP
  END DO
END DO
ko = 1
! extract diagonals and accumulate remaining matrix.
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    skip_to_51_6: BLOCK
      DO l = 1, idiag
        skip_to_52_2: BLOCK
          IF (j - i .NE. ioff(l)) THEN
            EXIT skip_to_52_2
          END IF
          diag(i, l) = a(k)
          EXIT skip_to_51_6
        END BLOCK skip_to_52_2
        CONTINUE
      END DO
      ! append element not in any diagonal to ao,jao,iao
      skip_to_51_5: BLOCK
        IF (job2 .EQ. 0) THEN
          EXIT skip_to_51_5
        END IF
        ao(ko) = a(k)
        jao(ko) = j
        ko = ko + 1
      END BLOCK skip_to_51_5
    END BLOCK skip_to_51_6
    CONTINUE
  END DO
  IF (job2 .NE. 0) ind(i + 1) = ko
END DO
IF (job2 .EQ. 0) RETURN
! finish with iao
iao(1) = 1
DO i = 2, n + 1
  iao(i) = ind(i)
END DO
RETURN
END PROCEDURE CSRToDIA

!----------------------------------------------------------------------------
!                                                                    DIAToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE DIAToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jj
INTEGER(I4B) :: ko
REAL(DFP) :: t

ia(1) = 1
ko = 1
DO i = 1, n
  DO jj = 1, idiag
    j = i + ioff(jj)
    skip_to_70_2: BLOCK
      IF (j .LT. 1 .OR. j .GT. n) THEN
        EXIT skip_to_70_2
      END IF
      t = diag(i, jj)
      skip_to_70_1: BLOCK
        IF (job .EQ. 0 .AND. t .EQ. 0.0_DFP) THEN
          EXIT skip_to_70_1
        END IF
        a(ko) = t
        ja(ko) = j
        ko = ko + 1
      END BLOCK skip_to_70_1
    END BLOCK skip_to_70_2
    CONTINUE
  END DO
  ia(i + 1) = ko
END DO
RETURN
END PROCEDURE DIAToCSR

!----------------------------------------------------------------------------
!                                                                    BSRToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE BSRToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: i1
INTEGER(I4B) :: i2
INTEGER(I4B) :: ij
INTEGER(I4B) :: ii
INTEGER(I4B) :: irow
INTEGER(I4B) :: j
INTEGER(I4B) :: jstart
INTEGER(I4B) :: k
INTEGER(I4B) :: krow
LOGICAL(LGT) :: val

val = (job .NE. 0)
irow = 1
krow = 1
iao(irow) = 1
DO ii = 1, n
  ! recall: n is the block-row dimension
  i1 = ia(ii)
  i2 = ia(ii + 1) - 1
  ! create m rows for each block row -- i.e., each k.
  DO i = 1, m
    DO k = i1, i2
      jstart = m*(ja(k) - 1)
      DO j = 1, m
        ij = (j - 1)*m + i
        IF (val) ao(krow) = a(ij, k)
        jao(krow) = jstart + j
        krow = krow + 1
      END DO
    END DO
    irow = irow + 1
    iao(irow) = krow
  END DO
END DO
RETURN
END PROCEDURE BSRToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToBSR
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToBSR
INTEGER(I4B) :: nr
INTEGER(I4B) :: m2
INTEGER(I4B) :: io
INTEGER(I4B) :: ko
INTEGER(I4B) :: ii
INTEGER(I4B) :: nlen
INTEGER(I4B) :: k
INTEGER(I4B) :: jpos
INTEGER(I4B) :: j
INTEGER(I4B) :: i
INTEGER(I4B) :: ij
INTEGER(I4B) :: jr
INTEGER(I4B) :: irow
LOGICAL(LGT) :: vals

! nr is the block-dimension of the output matrix.
ierr = 0
IF (m*m .GT. na) ierr = 2
IF (m .EQ. 0) ierr = 1
IF (ierr .NE. 0) RETURN
vals = (job .GT. 0)
nr = 1 + (nrow - 1)/m
m2 = m*m
ko = 1
io = 1
iao(io) = 1
nlen = 0
! iw determines structure of block-row (nonzero indicator)
DO j = 1, nr
  iw(j) = 0
END DO
! big loop -- leap by m rows each time.
DO ii = 1, nrow, m
  irow = 0
  ! go through next m rows -- make sure not to go beyond nrow.
  DO WHILE (ii + irow .LE. nrow .AND. irow .LE. m - 1)
    DO k = ia(ii + irow), ia(ii + irow + 1) - 1
      ! block column index = (scalar column index -1) / m + 1
      j = ja(k) - 1
      jr = j/m + 1
      j = j - (jr - 1)*m
      jpos = iw(jr)
      IF (jpos .EQ. 0) THEN
        ! create a new block
        iw(jr) = ko
        jao(ko) = jr
        IF (vals) THEN
          ! initialize new block to zero -- then copy nonzero element
          DO i = 1, m2
            ao(i, ko) = 0.0_DFP
          END DO
          ij = j*m + irow + 1
          ao(ij, ko) = a(k)
        END IF
        ko = ko + 1
      ELSE
        ! copy column index and nonzero element
        jao(jpos) = jr
        ij = j*m + irow + 1
        IF (vals) ao(ij, jpos) = a(k)
      END IF
    END DO
    irow = irow + 1
  END DO
  ! refresh iw
  DO j = iao(io), ko - 1
    iw(jao(j)) = 0
  END DO
  IF (job .EQ. -1) THEN
    nlen = nlen + ko - 1
    ko = 1
  ELSE
    io = io + 1
    iao(io) = ko
  END IF
END DO
IF (job .EQ. -1) iao(1) = nlen
RETURN
END PROCEDURE CSRToBSR

!----------------------------------------------------------------------------
!                                                                    CSRToBND
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToBND
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: m
INTEGER(I4B) :: mdiag

ierr = 0
IF (job .EQ. 1) CALL CSRGetLowerUpperBandwidth(n, ja, ia, ml, mu)
m = ml + mu + 1
IF (lowd .EQ. 0) lowd = m
IF (m .GT. lowd) ierr = -2
IF (lowd .GT. nabd .OR. lowd .LT. 0) ierr = -1
IF (ierr .LT. 0) RETURN
DO i = 1, m
  ii = lowd - i + 1
  DO j = 1, n
    abd(ii, j) = 0.0_DFP
  END DO
END DO
mdiag = lowd - ml
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    abd(i - j + mdiag, j) = a(k)
  END DO
END DO
RETURN
END PROCEDURE CSRToBND

!----------------------------------------------------------------------------
!                                                                    BNDToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE BNDToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: irow
INTEGER(I4B) :: j
INTEGER(I4B) :: ko
REAL(DFP) :: t

ierr = 0
IF (lowd .GT. nabd .OR. lowd .LE. 0) THEN
  ierr = -1
  RETURN
END IF
ko = 1
ia(1) = 1
DO irow = 1, n
  i = lowd
  skip_to_21_1: BLOCK
    DO j = irow - ml, irow + mu
      skip_to_19_3: BLOCK
        IF (j .LE. 0) THEN
          EXIT skip_to_19_3
        END IF
        IF (j .GT. n) THEN
          EXIT skip_to_21_1
        END IF
        t = abd(i, j)
        skip_to_19_2: BLOCK
          IF (t .EQ. 0.0_DFP) THEN
            EXIT skip_to_19_2
          END IF
          IF (ko .GT. nlen) THEN
            ierr = irow
            RETURN
          END IF
          a(ko) = t
          ja(ko) = j
          ko = ko + 1
        END BLOCK skip_to_19_2
      END BLOCK skip_to_19_3
      i = i - 1
    END DO
  ! end for row irow
  END BLOCK skip_to_21_1
  ia(irow + 1) = ko
END DO
RETURN
END PROCEDURE BNDToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToSSK
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToSSK
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: kend
INTEGER(I4B) :: ml
INTEGER(I4B) :: nnz

ierr = 0
isky(1) = 0
DO i = 1, n
  ml = 0
  DO k = ia(i), ia(i + 1) - 1
    ml = MAX(ml, i - ja(k) + 1)
  END DO
  isky(i + 1) = isky(i) + ml
END DO
! test if there is enough space  asky to do the copying.
nnz = isky(n + 1)
IF (nnz .GT. nzmax) THEN
  ierr = nnz
  RETURN
END IF
! fill asky with zeros.
DO k = 1, nnz
  asky(k) = 0.0_DFP
END DO
! copy nonzero elements.
DO i = 1, n
  kend = isky(i + 1)
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (j .LE. i) asky(kend + j - i) = a(k)
  END DO
END DO
! modify pointer according to imod if necessary.
IF (imod .EQ. 0) RETURN
IF (imod .EQ. 1) THEN
  DO k = 1, n + 1
    isky(k) = isky(k) + 1
  END DO
END IF
IF (imod .EQ. 2) THEN
  DO k = 1, n
    isky(k) = isky(k + 1)
  END DO
END IF
RETURN
END PROCEDURE CSRToSSK

!----------------------------------------------------------------------------
!                                                                    SSKToSSR
!----------------------------------------------------------------------------

MODULE PROCEDURE SSKToSSR
INTEGER(I4B) :: k
INTEGER(I4B) :: next
INTEGER(I4B) :: kend
INTEGER(I4B) :: kstart
INTEGER(I4B) :: i
INTEGER(I4B) :: j

ierr = 0
! check for validity of imod
IF (imod .NE. 0 .AND. imod .NE. 1 .AND. imod .NE. 2) THEN
  ierr = -1
  RETURN
END IF
! next  = pointer to next available position in output matrix
! kend  = pointer to end of current row in skyline matrix.
next = 1
! set kend = start position -1 in  skyline matrix.
kend = 0
IF (imod .EQ. 1) kend = isky(1) - 1
IF (imod .EQ. 0) kend = isky(1)
! loop through all rows
DO i = 1, n
  ! get beginnning and end of skyline  row
  kstart = kend + 1
  IF (imod .EQ. 0) kend = isky(i + 1)
  IF (imod .EQ. 1) kend = isky(i + 1) - 1
  IF (imod .EQ. 2) kend = isky(i)
  ! save value of pointer to ith row in output matrix.
  ! isky(i) is read before this, because iao and isky can be the same array.
  iao(i) = next
  ! copy element into output matrix unless it is a zero element.
  DO k = kstart, kend
    skip_to_40_1: BLOCK
      IF (asky(k) .EQ. 0.0_DFP) THEN
        EXIT skip_to_40_1
      END IF
      IF (next .GT. nzmax) THEN
        ierr = i
        RETURN
      END IF
      j = i - (kend - k)
      jao(next) = j
      ao(next) = asky(k)
      next = next + 1
    END BLOCK skip_to_40_1
    CONTINUE
  END DO
END DO
iao(n + 1) = next
RETURN
END PROCEDURE SSKToSSR

!----------------------------------------------------------------------------
!                                                                    CSRToJAD
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToJAD
INTEGER(I4B) :: i
INTEGER(I4B) :: ilo
INTEGER(I4B) :: j
INTEGER(I4B) :: jj
INTEGER(I4B) :: k
INTEGER(I4B) :: k0
INTEGER(I4B) :: k1
INTEGER(I4B) :: nlen

! define initial iperm and get lengths of each row
! jao is used a work vector to store tehse lengths
idiag = 0
ilo = nrow
DO j = 1, nrow
  iperm(j) = j
  nlen = ia(j + 1) - ia(j)
  ilo = MIN(ilo, nlen)
  idiag = MAX(idiag, nlen)
  jao(j) = nlen
END DO
! call sorter to get permutation. use iao as work array.
CALL CountingSortDescending(jao, nrow, iao, iperm, ilo, idiag)
! define output data structure. first lengths of j-diagonals
DO j = 1, MAX(nrow, idiag)
  iao(j) = 0
END DO
DO k = 1, nrow
  nlen = jao(iperm(k))
  DO i = 1, nlen
    iao(i) = iao(i) + 1
  END DO
END DO
! get the output matrix itself
k1 = 1
k0 = k1
DO jj = 1, idiag
  nlen = iao(jj)
  DO k = 1, nlen
    i = ia(iperm(k)) + jj - 1
    ao(k1) = a(i)
    jao(k1) = ja(i)
    k1 = k1 + 1
  END DO
  iao(jj) = k0
  k0 = k1
END DO
iao(idiag + 1) = k1
RETURN
END PROCEDURE CSRToJAD

!----------------------------------------------------------------------------
!                                                                    JADToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE JADToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jj
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: kpos
INTEGER(I4B) :: nlen

! determine first the pointers for output matrix. Go through the
! structure once:
DO j = 1, nrow
  jao(j) = 0
END DO
! compute the lengths of each row of output matrix -
DO i = 1, idiag
  nlen = ia(i + 1) - ia(i)
  DO k = 1, nlen
    jao(iperm(k)) = jao(iperm(k)) + 1
  END DO
END DO
! remember to permute
kpos = 1
iao(1) = 1
DO i = 1, nrow
  kpos = kpos + jao(i)
  iao(i + 1) = kpos
END DO
! copy elemnts one at a time.
DO jj = 1, idiag
  k1 = ia(jj) - 1
  nlen = ia(jj + 1) - k1 - 1
  DO k = 1, nlen
    kpos = iao(iperm(k))
    ao(kpos) = a(k1 + k)
    jao(kpos) = ja(k1 + k)
    iao(iperm(k)) = kpos + 1
  END DO
END DO
! rewind pointers
DO j = nrow, 1, -1
  iao(j + 1) = iao(j)
END DO
iao(1) = 1
RETURN
END PROCEDURE JADToCSR

!----------------------------------------------------------------------------
!                                                      CountingSortDescending
!----------------------------------------------------------------------------

MODULE PROCEDURE CountingSortDescending
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: ivalj

DO i = ilo, ihi
  icnt(i) = 0
END DO
DO i = 1, n
  icnt(ival(i)) = icnt(ival(i)) + 1
END DO
DO i = ihi - 1, ilo, -1
  icnt(i) = icnt(i) + icnt(i + 1)
END DO
DO j = n, 1, -1
  ivalj = ival(j)
  indx(icnt(ivalj)) = j
  icnt(ivalj) = icnt(ivalj) - 1
END DO
RETURN
END PROCEDURE CountingSortDescending

!----------------------------------------------------------------------------
!                                                                    COOToELL
!----------------------------------------------------------------------------

MODULE PROCEDURE COOToELL
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: ip
REAL(DFP) :: zero
LOGICAL(LGT) :: copyval

PARAMETER(zero=0.0_DFP)
copyval = (job .NE. 0)
IF (lda .LT. n) THEN
  ierr = -1
  RETURN
END IF
! .. use the last column of JAO as workspace
! .. initialize the work space
DO i = 1, n
  jao(i, ncmax) = 0
END DO
nc = 0
! .. go through ia and ja to find out number nonzero per row
DO k = 1, nnz
  i = ia(k)
  jao(i, ncmax) = jao(i, ncmax) + 1
END DO
! .. maximum number of nonzero per row
nc = 0
DO i = 1, n
  IF (nc .LT. jao(i, ncmax)) nc = jao(i, ncmax)
  jao(i, ncmax) = 0
END DO
! .. if nc > ncmax retrun now
IF (nc .GT. ncmax) THEN
  ierr = nc
  RETURN
END IF
! .. go through ia and ja to copy the matrix to AO and JAO.
! .. jao(i,ncmax) holds minus the count of row i, so that it stays
! .. distinguishable from a column index once a full row overwrites it.
DO k = 1, nnz
  i = ia(k)
  j = ja(k)
  ip = 1 - jao(i, ncmax)
  IF (ip .LT. ncmax) jao(i, ncmax) = -ip
  IF (copyval) ao(i, ip) = a(k)
  jao(i, ip) = j
END DO
! .. fill the unspecified elements of AO and JAO with zero diagonals.
! .. (ia holds row indices here, so row counts come from jao(:,ncmax).)
DO i = 1, n
  IF (jao(i, ncmax) .GT. 0) CYCLE
  DO j = 1 - jao(i, ncmax), nc
    jao(i, j) = i
    IF (copyval) ao(i, j) = zero
  END DO
END DO
ierr = 0
RETURN
END PROCEDURE COOToELL

!----------------------------------------------------------------------------
!                                                             COOToELLChecked
!----------------------------------------------------------------------------

MODULE PROCEDURE COOToELLChecked
INTEGER(I4B) :: ii
INTEGER(I4B) :: in
INTEGER(I4B) :: inn
INTEGER(I4B) :: innz
INTEGER(I4B) :: is
INTEGER(I4B) :: k
INTEGER(I4B) :: icount

! Initial error parameter to zero:
ierr = 0
! Initial output arrays to zero:
DO in = 1, ner
  DO innz = 1, n
    jac(innz, in) = n
    ac(innz, in) = 0.0_DFP
  END DO
END DO
! Assign nonzero elements of the sparse matrix (stored in the one
! dimensional array A to the two dimensional array AC.
! Also, assign the correct values with information about their
! column indices to the two dimensional array KA. And at the same
! time count the number of nonzeros in each row so that the
! parameter NCMAX equals the maximum number of nonzeros in any row
! of the sparse matrix.
ncmax = 1
DO is = 1, n
  k = 0
  DO ii = 1, nnz
    IF (ia(ii) .EQ. is) THEN
      k = k + 1
      IF (k .LE. ner) THEN
        ac(is, k) = a(ii)
        jac(is, k) = ja(ii)
      END IF
    END IF
  END DO
  IF (k .GE. ncmax) ncmax = k
END DO
! Perform some simple error checks:
! Check maximum number of nonzeros in each row:
IF (ncmax .EQ. ner) ierr = 0
IF (ncmax .GT. ner) THEN
  ierr = -1
  RETURN
END IF
! Check if there are any zero columns in AC:
DO in = 1, ncmax
  icount = 0
  DO inn = 1, n
    IF (ac(inn, in) .NE. 0.0_DFP) icount = 1
  END DO
  IF (icount .EQ. 0) THEN
    ierr = 1
    RETURN
  END IF
END DO
! Check if there are any zero rows in AC:
DO inn = 1, n
  icount = 0
  DO in = 1, ncmax
    IF (ac(inn, in) .NE. 0.0_DFP) icount = 1
  END DO
  IF (icount .EQ. 0) THEN
    ierr = 2
    RETURN
  END IF
END DO
RETURN
END PROCEDURE COOToELLChecked

!----------------------------------------------------------------------------
!                                                                    CSRToUSS
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToUSS
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: kl
INTEGER(I4B) :: ku

! determine U's data structure first
DO i = 1, nrow + 1
  iau(i) = 0
END DO
DO i = 1, nrow
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    IF (j .GT. i) iau(j + 1) = iau(j + 1) + 1
  END DO
END DO
! compute pointers from lengths
iau(1) = 1
DO i = 1, nrow
  iau(i + 1) = iau(i) + iau(i + 1)
  ial(i + 1) = ial(i) + ial(i + 1)
END DO
! now do the extractions. scan all rows.
kl = 1
ial(1) = kl
DO i = 1, nrow
  diag(i) = 0.0_DFP
  ! scan all elements in a row
  DO k = ia(i), ia(i + 1) - 1
    j = ja(k)
    ! if in upper part, store in row j (of transp(U) )
    IF (j .GT. i) THEN
      ku = iau(j)
      au(ku) = a(k)
      jau(ku) = i
      iau(j) = ku + 1
    ELSE IF (j .EQ. i) THEN
      diag(i) = a(k)
    ELSE IF (j .LT. i) THEN
      al(kl) = a(k)
      jal(kl) = j
      kl = kl + 1
    END IF
  END DO
  ial(i + 1) = kl
END DO
! readjust iau
DO i = nrow, 1, -1
  iau(i + 1) = iau(i)
END DO
iau(1) = 1
END PROCEDURE CSRToUSS

!----------------------------------------------------------------------------
!                                                                    USSToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE USSToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jak
INTEGER(I4B) :: k
INTEGER(I4B) :: ka

! count elements in lower part + diagonal
DO i = 1, nrow
  ia(i + 1) = ial(i + 1) - ial(i) + 1
END DO
! count elements in upper part
DO i = 1, nrow
  DO k = iau(i), iau(i + 1) - 1
    j = jau(k)
    ia(j + 1) = ia(j + 1) + 1
  END DO
END DO
! compute pointers from lengths
ia(1) = 1
DO i = 1, nrow
  ia(i + 1) = ia(i) + ia(i + 1)
END DO
! copy lower part + diagonal
DO i = 1, nrow
  ka = ia(i)
  DO k = ial(i), ial(i + 1) - 1
    a(ka) = al(k)
    ja(ka) = jal(k)
    ka = ka + 1
  END DO
  a(ka) = diag(i)
  ja(ka) = i
  ia(i) = ka + 1
END DO
! copy upper part
DO i = 1, nrow
  DO k = iau(i), iau(i + 1) - 1
    ! row number
    jak = jau(k)
    ! where element goes
    ka = ia(jak)
    a(ka) = au(k)
    ja(ka) = i
    ia(jak) = ka + 1
  END DO
END DO
! readjust ia
DO i = nrow, 1, -1
  ia(i + 1) = ia(i)
END DO
ia(1) = 1
END PROCEDURE USSToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToSSS
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToSSS
INTEGER(I4B) :: i
INTEGER(I4B) :: jak
INTEGER(I4B) :: k
INTEGER(I4B) :: kl
INTEGER(I4B) :: ku

! extract lower part and diagonal.
kl = 1
ial(1) = kl
DO i = 1, nrow
  diag(i) = 0.0_DFP
  ! scan all elements in a row
  DO k = ia(i), ia(i + 1) - 1
    jak = ja(k)
    IF (jak .EQ. i) THEN
      diag(i) = a(k)
    ELSE IF (jak .LT. i) THEN
      al(kl) = a(k)
      jal(kl) = jak
      kl = kl + 1
    END IF
  END DO
  ial(i + 1) = kl
END DO
! sort if not sorted
IF (.NOT. sorted) THEN
  CALL CSRSort(nrow, al, jal, ial, .TRUE.)
END IF
! copy u
DO i = 1, nrow
  ! scan all elements in a row
  DO k = ia(i), ia(i + 1) - 1
    jak = ja(k)
    IF (jak .GT. i) THEN
      ku = ial(jak)
      au(ku) = a(k)
      ial(jak) = ku + 1
    END IF
  END DO
END DO
! readjust ial
DO i = nrow, 1, -1
  ial(i + 1) = ial(i)
END DO
ial(1) = 1
END PROCEDURE CSRToSSS

!----------------------------------------------------------------------------
!                                                                    SSSToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE SSSToCSR
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jak
INTEGER(I4B) :: k
INTEGER(I4B) :: ka

! count elements in lower part + diagonal
DO i = 1, nrow
  ia(i + 1) = ial(i + 1) - ial(i) + 1
END DO
! count elements in upper part
DO i = 1, nrow
  DO k = ial(i), ial(i + 1) - 1
    j = jal(k)
    ia(j + 1) = ia(j + 1) + 1
  END DO
END DO
! compute pointers from lengths
ia(1) = 1
DO i = 1, nrow
  ia(i + 1) = ia(i) + ia(i + 1)
END DO
! copy lower part + diagonal
DO i = 1, nrow
  ka = ia(i)
  DO k = ial(i), ial(i + 1) - 1
    a(ka) = al(k)
    ja(ka) = jal(k)
    ka = ka + 1
  END DO
  a(ka) = diag(i)
  ja(ka) = i
  ia(i) = ka + 1
END DO
! copy upper part
DO i = 1, nrow
  DO k = ial(i), ial(i + 1) - 1
    ! row number
    jak = jal(k)
    ! where element goes
    ka = ia(jak)
    a(ka) = au(k)
    ja(ka) = i
    ia(jak) = ka + 1
  END DO
END DO
! readjust ia
DO i = nrow, 1, -1
  ia(i + 1) = ia(i)
END DO
ia(1) = 1
END PROCEDURE SSSToCSR

!----------------------------------------------------------------------------
!                                                                    CSRToVBR
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRToVBR
INTEGER(I4B) :: ncol
INTEGER(I4B) :: nb
INTEGER(I4B) :: neqr
INTEGER(I4B) :: numc
INTEGER(I4B) :: a0
INTEGER(I4B) :: b0
INTEGER(I4B) :: b1
INTEGER(I4B) :: k0
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jj
INTEGER(I4B) :: jnew
LOGICAL(LGT) :: sorted

ierr = 0
! sort matrix by column indices
CALL CSRIsSorted(n, ia, ja, sorted)
IF (.NOT. sorted) THEN
  CALL CSRSort(n, a, ja, ia, .TRUE.)
END IF
IF (job .EQ. 1 .OR. job .EQ. 2) THEN
  ! need to zero workspace; first find ncol
  ncol = 0
  DO i = 1, n
    IF (ia(i + 1) .GT. ia(i)) ncol = MAX(ncol, ja(ia(i + 1) - 1))
  END DO
  DO i = 1, ncol
    iwk(i) = 0
  END DO
  CALL CSRGetBlockRows(n, ia, ja, nr, kvstr)
  CALL CSRGetBlockColumns(n, ia, ja, nc, kvstc, iwk)
END IF
! check if want conformal partitioning
IF (job .EQ. 2) THEN
  IF (kvstr(nr + 1) .NE. kvstc(nc + 1)) THEN
    ierr = 3
    RETURN
  END IF
  ! use iwk temporarily
  CALL MergeBlockPartitions(nr, kvstr, nc, kvstc, nb, iwk)
  nr = nb
  nc = nb
  DO i = 1, nb + 1
    kvstr(i) = iwk(i)
    kvstc(i) = iwk(i)
  END DO
END IF
! inverse kvst (scalar col number) = block col number
! stored in iwk(1:n)
DO i = 1, nc
  DO j = kvstc(i), kvstc(i + 1) - 1
    iwk(j) = i
  END DO
END DO
ncol = kvstc(nc + 1) - 1
! jump to conversion routine
skip_to_400_1: BLOCK
  IF (job .EQ. 0) THEN
    EXIT skip_to_400_1
  END IF
  ! Fast conversion for computed block partitioning
  a0 = 1
  b0 = 1
  k0 = 1
  kb(1) = 1
  ! loop on block rows
  DO i = 1, nr
    neqr = kvstr(i + 1) - kvstr(i)
    numc = ia(kvstr(i) + 1) - ia(kvstr(i))
    ib(i) = k0
    ! loop on first row in block row to determine block sparsity
    j = 0
    DO jj = ia(kvstr(i)), ia(kvstr(i) + 1) - 1
      jnew = iwk(ja(jj))
      IF (jnew .NE. j) THEN
        ! check there is enough space in kb and jb arrays
        IF (k0 + 1 .GT. nkmax) THEN
          ierr = 1
          CALL Display(val=i, &
                       msg="CSRToVBR: no space in kb for block row ")
          RETURN
        END IF
        ! set entries for this block
        j = jnew
        b0 = b0 + neqr*(kvstc(j + 1) - kvstc(j))
        kb(k0 + 1) = b0
        jb(k0) = j
        k0 = k0 + 1
      END IF
    END DO
    ! loop on scalar rows in block row
    DO ii = 0, neqr - 1
      b1 = kb(ib(i)) + ii
      ! loop on elements in a scalar row
      DO jj = 1, numc
        ! check there is enough space in b array
        IF (b1 .GT. nzmax) THEN
          ierr = 2
          CALL Display(val=i, &
                       msg="CSRToVBR: no space in b for block row ")
          RETURN
        END IF
        b(b1) = a(a0)
        b1 = b1 + neqr
        a0 = a0 + 1
      END DO
    END DO
  END DO
  ib(nr + 1) = k0
  RETURN
! Conversion for user supplied block partitioning
END BLOCK skip_to_400_1
CONTINUE
! initialize workspace for sparsity indicator
DO i = ncol + 1, ncol + nc
  iwk(i) = 0
END DO
k0 = 1
kb(1) = 1
! find sparsity of block rows
DO i = 1, nr
  neqr = kvstr(i + 1) - kvstr(i)
  numc = ia(kvstr(i) + 1) - ia(kvstr(i))
  ib(i) = k0
  ! loop on all the elements in the block row to determine block sparsity
  DO jj = ia(kvstr(i)), ia(kvstr(i + 1)) - 1
    iwk(iwk(ja(jj)) + ncol) = 1
  END DO
  ! use sparsity to set jb and kb arrays
  DO j = 1, nc
    IF (iwk(j + ncol) .NE. 0) THEN
      ! check there is enough space in kb and jb arrays
      IF (k0 + 1 .GT. nkmax) THEN
        ierr = 1
        CALL Display(val=i, &
                     msg="CSRToVBR: no space in kb for block row ")
        RETURN
      END IF
      kb(k0 + 1) = kb(k0) + neqr*(kvstc(j + 1) - kvstc(j))
      jb(k0) = j
      k0 = k0 + 1
      iwk(j + ncol) = 0
    END IF
  END DO
END DO
ib(nr + 1) = k0
! Fill b with entries from a by traversing VBR data structure.
a0 = 1
! loop on block rows
DO i = 1, nr
  neqr = kvstr(i + 1) - kvstr(i)
  ! loop on scalar rows in block row
  DO ii = 0, neqr - 1
    b0 = kb(ib(i)) + ii
    ! loop on block columns
    DO j = ib(i), ib(i + 1) - 1
      ! loop on scalar columns within block column
      DO jj = kvstc(jb(j)), kvstc(jb(j) + 1) - 1
        ! check there is enough space in b array
        IF (b0 .GT. nzmax) THEN
          ierr = 2
          CALL Display(val=i, &
                       msg="CSRToVBR: no space in b for block row ")
          RETURN
        END IF
        IF (a0 .GE. ia(kvstr(i) + ii + 1)) THEN
          b(b0) = 0.0_DFP
        ELSE
          IF (jj .EQ. ja(a0)) THEN
            b(b0) = a(a0)
            a0 = a0 + 1
          ELSE
            b(b0) = 0.0_DFP
          END IF
        END IF
        b0 = b0 + neqr
      ! endloop on scalar columns
      END DO
    ! endloop on block columns
    END DO
    CONTINUE
  END DO
END DO
RETURN
END PROCEDURE CSRToVBR

!----------------------------------------------------------------------------
!                                                                    VBRToCSR
!----------------------------------------------------------------------------

MODULE PROCEDURE VBRToCSR
INTEGER(I4B) :: neqr
INTEGER(I4B) :: numc
INTEGER(I4B) :: a0
INTEGER(I4B) :: b0
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jj

ierr = 0
a0 = 1
b0 = 1
! loop on block rows
DO i = 1, nr
  ! set num of rows in block row, and num of nonzero cols in row
  neqr = kvstr(i + 1) - kvstr(i)
  numc = (kb(ib(i + 1)) - kb(ib(i)))/neqr
  ! loop on scalar rows in block row
  DO ii = 0, neqr - 1
    ia(kvstr(i) + ii) = a0
    ! check there is enough space in ja and a arrays
    IF (a0 + numc - 1 .GT. nzmax) THEN
      ierr = -(kvstr(i) + ii)
      CALL Display(val=-ierr, &
                   msg="VBRToCSR: no space for row ")
      RETURN
    END IF
    b0 = kb(ib(i)) + ii
    ! loop on elements in a scalar row
    DO j = ib(i), ib(i + 1) - 1
      DO jj = kvstc(jb(j)), kvstc(jb(j) + 1) - 1
        ja(a0) = jj
        a(a0) = b(b0)
        a0 = a0 + 1
        b0 = b0 + neqr
      END DO
    END DO
  END DO
! endloop on block rows
END DO
ia(kvstr(nr + 1)) = a0
RETURN
END PROCEDURE VBRToCSR

!----------------------------------------------------------------------------
!                                                                 CSRIsSorted
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRIsSorted
INTEGER(I4B) :: i
INTEGER(I4B) :: j

DO i = 1, n
  DO j = ia(i) + 1, ia(i + 1) - 1
    IF (ja(j - 1) .GE. ja(j)) THEN
      sorted = .FALSE.
      RETURN
    END IF
  END DO
END DO
sorted = .TRUE.
RETURN
END PROCEDURE CSRIsSorted

END SUBMODULE Methods

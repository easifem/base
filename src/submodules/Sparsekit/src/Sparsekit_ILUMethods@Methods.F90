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
! summary: Incomplete LU factorizations and preconditioned solves
!
! The interfaces in `Sparsekit_ILUMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_ILUMethods`

SUBMODULE(Sparsekit_ILUMethods) Methods
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
USE F95_BLAS, ONLY: AXPY
USE F95_BLAS, ONLY: DOT
USE F95_BLAS, ONLY: NRM2
USE Sparsekit_MatvecMethods, ONLY: CSRMatVec
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                        ILUT
!----------------------------------------------------------------------------

MODULE PROCEDURE ILUT
INTEGER(I4B) :: ju0
INTEGER(I4B) :: k
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: j
INTEGER(I4B) :: ii
INTEGER(I4B) :: i
INTEGER(I4B) :: lenl
INTEGER(I4B) :: lenu
INTEGER(I4B) :: jj
INTEGER(I4B) :: jrow
INTEGER(I4B) :: jpos
INTEGER(I4B) :: nlen
REAL(DFP) :: tnorm
REAL(DFP) :: t
REAL(DFP) :: s
REAL(DFP) :: fact

IF (lfil .LT. 0) THEN
  ierr = -4
  RETURN
END IF
! initialize ju0 (points to next element to be added to alu,jlu)
! and pointer array.
ju0 = n + 2
jlu(1) = ju0
! initialize nonzero indicator array.
DO j = 1, n
  jw(n + j) = 0
END DO
! beginning of main loop.
DO ii = 1, n
  j1 = ia(ii)
  j2 = ia(ii + 1) - 1
  tnorm = 0.0_DFP
  DO k = j1, j2
    tnorm = tnorm + ABS(a(k))
  END DO
  IF (tnorm .EQ. 0.0) THEN
    ierr = -5
    RETURN
  END IF
  tnorm = tnorm/REAL(j2 - j1 + 1)
  ! unpack L-part and U-part of row of A in arrays w
  lenu = 1
  lenl = 0
  jw(ii) = ii
  w(ii) = 0.0
  jw(n + ii) = ii
  DO j = j1, j2
    k = ja(j)
    t = a(j)
    IF (k .LT. ii) THEN
      lenl = lenl + 1
      jw(lenl) = k
      w(lenl) = t
      jw(n + k) = lenl
    ELSE IF (k .EQ. ii) THEN
      w(ii) = t
    ELSE
      lenu = lenu + 1
      jpos = ii + lenu - 1
      jw(jpos) = k
      w(jpos) = t
      jw(n + k) = jpos
    END IF
  END DO
  jj = 0
  nlen = 0
  ! eliminate previous rows
  skip_to_160_3: BLOCK
    repeat_from_150_2: DO
      repeat_from_150_1: DO
        jj = jj + 1
        IF (jj .GT. lenl) THEN
          EXIT skip_to_160_3
        END IF
        ! in order to do the elimination in the correct order we must select
        ! the smallest column index among jw(k), k=jj+1, ..., lenl.
        jrow = jw(jj)
        k = jj
        ! determine smallest column index
        DO j = jj + 1, lenl
          IF (jw(j) .LT. jrow) THEN
            jrow = jw(j)
            k = j
          END IF
        END DO
        IF (k .NE. jj) THEN
          ! exchange in jw
          j = jw(jj)
          jw(jj) = jw(k)
          jw(k) = j
          ! exchange in jr
          jw(n + jrow) = jj
          jw(n + j) = k
          ! exchange in w
          s = w(jj)
          w(jj) = w(k)
          w(k) = s
        END IF
        ! zero out element in row by setting jw(n+jrow) to zero.
        jw(n + jrow) = 0
        ! get the multiplier for row to be eliminated (jrow).
        fact = w(jj)*alu(jrow)
        IF (ABS(fact) .LE. droptol) THEN
          CYCLE repeat_from_150_1
        END IF
        EXIT repeat_from_150_1
      END DO repeat_from_150_1
      ! combine current row and row jrow
      DO k = ju(jrow), jlu(jrow + 1) - 1
        s = fact*alu(k)
        j = jlu(k)
        jpos = jw(n + j)
        IF (j .GE. ii) THEN
          ! dealing with upper part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenu = lenu + 1
            IF (lenu .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            i = ii + lenu - 1
            jw(i) = j
            jw(n + j) = i
            w(i) = -s
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
          END IF
        ELSE
          ! dealing  with lower part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenl = lenl + 1
            IF (lenl .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(lenl) = j
            jw(n + j) = lenl
            w(lenl) = -s
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
          END IF
        END IF
      END DO
      ! store this pivot element -- (from left to right -- no danger of
      ! overlap with the working elements in L (pivots).
      nlen = nlen + 1
      w(nlen) = fact
      jw(nlen) = jrow
      CYCLE repeat_from_150_2
      EXIT repeat_from_150_2
    END DO repeat_from_150_2
  END BLOCK skip_to_160_3
  CONTINUE
  ! reset double-pointer to zero (U-part)
  DO k = 1, lenu
    jw(n + jw(ii + k - 1)) = 0
  END DO
  ! update L-matrix
  lenl = nlen
  nlen = min0(lenl, lfil)
  ! sort by quick-split
  CALL QuickSplit(w, jw, lenl, nlen)
  ! store L-part
  DO k = 1, nlen
    IF (ju0 .GT. iwk) THEN
      ierr = -2
      RETURN
    END IF
    alu(ju0) = w(k)
    jlu(ju0) = jw(k)
    ju0 = ju0 + 1
  END DO
  ! save pointer to beginning of row ii of U
  ju(ii) = ju0
  ! update U-matrix -- first apply dropping strategy
  nlen = 0
  DO k = 1, lenu - 1
    IF (ABS(w(ii + k)) .GT. droptol*tnorm) THEN
      nlen = nlen + 1
      w(ii + nlen) = w(ii + k)
      jw(ii + nlen) = jw(ii + k)
    END IF
  END DO
  lenu = nlen + 1
  nlen = MIN(lenu - 1, lfil)
  ! no need to sort if the row keeps all its elements
  IF (nlen .LT. lenu - 1) CALL QuickSplit(w(ii + 1), jw(ii + 1), lenu - 1, &
    nlen)
  ! copy
  t = ABS(w(ii))
  IF (ju0 + nlen - 1 .GT. iwk) THEN
    ierr = -3
    RETURN
  END IF
  DO k = ii + 1, ii + nlen
    jlu(ju0) = jw(k)
    alu(ju0) = w(k)
    t = t + ABS(w(k))
    ju0 = ju0 + 1
  END DO
  ! store inverse of diagonal element of u
  IF (w(ii) .EQ. 0.0) w(ii) = (0.0001 + droptol)*tnorm
  alu(ii) = 1.0_DFP/w(ii)
  ! update pointer to beginning of next row of U.
  jlu(ii + 1) = ju0
! end main loop
END DO
ierr = 0
RETURN
! error. Matrix must be wrong.
ierr = -1
RETURN
! insufficient storage in L.
ierr = -2
RETURN
! insufficient storage in U.
ierr = -3
RETURN
! illegal lfil entered.
ierr = -4
RETURN
! zero row encountered
ierr = -5
RETURN
END PROCEDURE ILUT

!----------------------------------------------------------------------------
!                                                                       ILUTP
!----------------------------------------------------------------------------

MODULE PROCEDURE ILUTP
INTEGER(I4B) :: k
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jrow
INTEGER(I4B) :: ju0
INTEGER(I4B) :: ii
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: jpos
INTEGER(I4B) :: nlen
INTEGER(I4B) :: imax
INTEGER(I4B) :: lenu
INTEGER(I4B) :: lenl
INTEGER(I4B) :: jj
INTEGER(I4B) :: icut
REAL(DFP) :: s
REAL(DFP) :: tmp
REAL(DFP) :: tnorm
REAL(DFP) :: xmax
REAL(DFP) :: xmax0
REAL(DFP) :: fact
REAL(DFP) :: t

IF (lfil .LT. 0) THEN
  ierr = -4
  RETURN
END IF
! initialize ju0 (points to next element to be added to alu,jlu)
! and pointer array.
ju0 = n + 2
jlu(1) = ju0
! integer double pointer array.
DO j = 1, n
  jw(n + j) = 0
  iperm(j) = j
  iperm(n + j) = j
END DO
! beginning of main loop.
DO ii = 1, n
  j1 = ia(ii)
  j2 = ia(ii + 1) - 1
  tnorm = 0.0_DFP
  DO k = j1, j2
    tnorm = tnorm + ABS(a(k))
  END DO
  IF (tnorm .EQ. 0.0) THEN
    ierr = -5
    RETURN
  END IF
  tnorm = tnorm/(j2 - j1 + 1)
  ! unpack L-part and U-part of row of A in arrays  w
  lenu = 1
  lenl = 0
  jw(ii) = ii
  w(ii) = 0.0
  jw(n + ii) = ii
  DO j = j1, j2
    k = iperm(n + ja(j))
    t = a(j)
    IF (k .LT. ii) THEN
      lenl = lenl + 1
      jw(lenl) = k
      w(lenl) = t
      jw(n + k) = lenl
    ELSE IF (k .EQ. ii) THEN
      w(ii) = t
    ELSE
      lenu = lenu + 1
      jpos = ii + lenu - 1
      jw(jpos) = k
      w(jpos) = t
      jw(n + k) = jpos
    END IF
  END DO
  jj = 0
  nlen = 0
  ! eliminate previous rows
  skip_to_160_3: BLOCK
    repeat_from_150_2: DO
      repeat_from_150_1: DO
        jj = jj + 1
        IF (jj .GT. lenl) THEN
          EXIT skip_to_160_3
        END IF
        ! in order to do the elimination in the correct order we must select
        ! the smallest column index among jw(k), k=jj+1, ..., lenl.
        jrow = jw(jj)
        k = jj
        ! determine smallest column index
        DO j = jj + 1, lenl
          IF (jw(j) .LT. jrow) THEN
            jrow = jw(j)
            k = j
          END IF
        END DO
        IF (k .NE. jj) THEN
          ! exchange in jw
          j = jw(jj)
          jw(jj) = jw(k)
          jw(k) = j
          ! exchange in jr
          jw(n + jrow) = jj
          jw(n + j) = k
          ! exchange in w
          s = w(jj)
          w(jj) = w(k)
          w(k) = s
        END IF
        ! zero out element in row by resetting jw(n+jrow) to zero.
        jw(n + jrow) = 0
        ! get the multiplier for row to be eliminated: jrow
        fact = w(jj)*alu(jrow)
        ! drop term if small
        IF (ABS(fact) .LE. droptol) THEN
          CYCLE repeat_from_150_1
        END IF
        EXIT repeat_from_150_1
      END DO repeat_from_150_1
      ! combine current row and row jrow
      DO k = ju(jrow), jlu(jrow + 1) - 1
        s = fact*alu(k)
        ! new column number
        j = iperm(n + jlu(k))
        jpos = jw(n + j)
        IF (j .GE. ii) THEN
          ! dealing with upper part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenu = lenu + 1
            i = ii + lenu - 1
            IF (lenu .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(i) = j
            jw(n + j) = i
            w(i) = -s
          ELSE
            ! no fill-in element
            w(jpos) = w(jpos) - s
          END IF
        ELSE
          ! dealing with lower part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenl = lenl + 1
            IF (lenl .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(lenl) = j
            jw(n + j) = lenl
            w(lenl) = -s
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
          END IF
        END IF
      END DO
      ! store this pivot element -- (from left to right -- no danger of
      ! overlap with the working elements in L (pivots).
      nlen = nlen + 1
      w(nlen) = fact
      jw(nlen) = jrow
      CYCLE repeat_from_150_2
      EXIT repeat_from_150_2
    END DO repeat_from_150_2
  END BLOCK skip_to_160_3
  CONTINUE
  ! reset double-pointer to zero (U-part)
  DO k = 1, lenu
    jw(n + jw(ii + k - 1)) = 0
  END DO
  ! update L-matrix
  lenl = nlen
  nlen = min0(lenl, lfil)
  ! sort by quick-split
  CALL QuickSplit(w, jw, lenl, nlen)
  ! store L-part -- in original coordinates ..
  DO k = 1, nlen
    IF (ju0 .GT. iwk) THEN
      ierr = -2
      RETURN
    END IF
    alu(ju0) = w(k)
    jlu(ju0) = iperm(jw(k))
    ju0 = ju0 + 1
  END DO
  ! save pointer to beginning of row ii of U
  ju(ii) = ju0
  ! update U-matrix -- first apply dropping strategy
  nlen = 0
  DO k = 1, lenu - 1
    IF (ABS(w(ii + k)) .GT. droptol*tnorm) THEN
      nlen = nlen + 1
      w(ii + nlen) = w(ii + k)
      jw(ii + nlen) = jw(ii + k)
    END IF
  END DO
  lenu = nlen + 1
  nlen = MIN(lenu - 1, lfil)
  ! no need to sort if the row keeps all its elements
  IF (nlen .LT. lenu - 1) CALL QuickSplit(w(ii + 1), jw(ii + 1), lenu - 1, &
    nlen)
  ! determine next pivot
  imax = ii
  xmax = ABS(w(imax))
  xmax0 = xmax
  icut = ii - 1 + mbloc - MOD(ii - 1, mbloc)
  DO k = ii + 1, ii + nlen
    t = ABS(w(k))
    IF (t .GT. xmax .AND. t*permtol .GT. xmax0 .AND. jw(k) .LE. icut) THEN
      imax = k
      xmax = t
    END IF
  END DO
  ! exchange w's
  tmp = w(ii)
  w(ii) = w(imax)
  w(imax) = tmp
  ! update iperm and reverse iperm
  j = jw(imax)
  i = iperm(ii)
  iperm(ii) = iperm(j)
  iperm(j) = i
  ! reverse iperm
  iperm(n + iperm(ii)) = ii
  iperm(n + iperm(j)) = j
  IF (ju0 + nlen - 1 .GT. iwk) THEN
    ierr = -3
    RETURN
  END IF
  ! copy U-part in original coordinates
  DO k = ii + 1, ii + nlen
    jlu(ju0) = iperm(jw(k))
    alu(ju0) = w(k)
    ju0 = ju0 + 1
  END DO
  ! store inverse of diagonal element of u
  IF (w(ii) .EQ. 0.0) w(ii) = (1.0e-4_DFP + droptol)*tnorm
  alu(ii) = 1.0_DFP/w(ii)
  ! update pointer to beginning of next row of U.
  jlu(ii + 1) = ju0
! end main loop
END DO
! permute all column indices of LU ...
DO k = jlu(1), jlu(n + 1) - 1
  jlu(k) = iperm(n + jlu(k))
END DO
! ...and of A
DO k = ia(1), ia(n + 1) - 1
  ja(k) = iperm(n + ja(k))
END DO
ierr = 0
RETURN
! error. Matrix must be wrong.
ierr = -1
RETURN
! insufficient storage in L.
ierr = -2
RETURN
! insufficient storage in U.
ierr = -3
RETURN
! illegal lfil entered.
ierr = -4
RETURN
! zero row encountered
ierr = -5
RETURN
END PROCEDURE ILUTP

!----------------------------------------------------------------------------
!                                                                        ILUD
!----------------------------------------------------------------------------

MODULE PROCEDURE ILUD
INTEGER(I4B) :: ju0
INTEGER(I4B) :: k
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: j
INTEGER(I4B) :: ii
INTEGER(I4B) :: i
INTEGER(I4B) :: lenl
INTEGER(I4B) :: lenu
INTEGER(I4B) :: jj
INTEGER(I4B) :: jrow
INTEGER(I4B) :: jpos
INTEGER(I4B) :: nlen
REAL(DFP) :: tnorm
REAL(DFP) :: t
REAL(DFP) :: s
REAL(DFP) :: fact
REAL(DFP) :: dropsum

ju0 = n + 2
jlu(1) = ju0
! initialize nonzero indicator array.
DO j = 1, n
  jw(n + j) = 0
END DO
! beginning of main loop.
DO ii = 1, n
  j1 = ia(ii)
  j2 = ia(ii + 1) - 1
  dropsum = 0.0_DFP
  tnorm = 0.0_DFP
  DO k = j1, j2
    tnorm = tnorm + ABS(a(k))
  END DO
  IF (tnorm .EQ. 0.0) THEN
    ierr = -3
    RETURN
  END IF
  tnorm = tnorm/REAL(j2 - j1 + 1)
  ! unpack L-part and U-part of row of A in arrays w
  lenu = 1
  lenl = 0
  jw(ii) = ii
  w(ii) = 0.0
  jw(n + ii) = ii
  DO j = j1, j2
    k = ja(j)
    t = a(j)
    IF (k .LT. ii) THEN
      lenl = lenl + 1
      jw(lenl) = k
      w(lenl) = t
      jw(n + k) = lenl
    ELSE IF (k .EQ. ii) THEN
      w(ii) = t
    ELSE
      lenu = lenu + 1
      jpos = ii + lenu - 1
      jw(jpos) = k
      w(jpos) = t
      jw(n + k) = jpos
    END IF
  END DO
  jj = 0
  nlen = 0
  ! eliminate previous rows
  skip_to_160_3: BLOCK
    repeat_from_150_2: DO
      repeat_from_150_1: DO
        jj = jj + 1
        IF (jj .GT. lenl) THEN
          EXIT skip_to_160_3
        END IF
        ! in order to do the elimination in the correct order we must select
        ! the smallest column index among jw(k), k=jj+1, ..., lenl.
        jrow = jw(jj)
        k = jj
        ! determine smallest column index
        DO j = jj + 1, lenl
          IF (jw(j) .LT. jrow) THEN
            jrow = jw(j)
            k = j
          END IF
        END DO
        IF (k .NE. jj) THEN
          ! exchange in jw
          j = jw(jj)
          jw(jj) = jw(k)
          jw(k) = j
          ! exchange in jr
          jw(n + jrow) = jj
          jw(n + j) = k
          ! exchange in w
          s = w(jj)
          w(jj) = w(k)
          w(k) = s
        END IF
        ! zero out element in row by resetting jw(n+jrow) to zero.
        jw(n + jrow) = 0
        ! drop term if small
        ! get the multiplier for row to be eliminated (jrow).
        fact = w(jj)*alu(jrow)
        ! drop term if small
        IF (ABS(fact) .LE. tol) THEN
          dropsum = dropsum + w(jj)
          CYCLE repeat_from_150_1
        END IF
        EXIT repeat_from_150_1
      END DO repeat_from_150_1
      ! combine current row and row jrow
      DO k = ju(jrow), jlu(jrow + 1) - 1
        s = fact*alu(k)
        j = jlu(k)
        jpos = jw(n + j)
        IF (j .GE. ii) THEN
          ! dealing with upper part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenu = lenu + 1
            IF (lenu .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            i = ii + lenu - 1
            jw(i) = j
            jw(n + j) = i
            w(i) = -s
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
          END IF
        ELSE
          ! dealing with lower part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenl = lenl + 1
            IF (lenl .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(lenl) = j
            jw(n + j) = lenl
            w(lenl) = -s
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
          END IF
        END IF
      END DO
      nlen = nlen + 1
      w(nlen) = fact
      jw(nlen) = jrow
      CYCLE repeat_from_150_2
      EXIT repeat_from_150_2
    END DO repeat_from_150_2
  END BLOCK skip_to_160_3
  CONTINUE
  ! reset double-pointer to zero (For U-part only)
  DO k = 1, lenu
    jw(n + jw(ii + k - 1)) = 0
  END DO
  ! update l-matrix
  DO k = 1, nlen
    IF (ju0 .GT. iwk) THEN
      ierr = -2
      RETURN
    END IF
    alu(ju0) = w(k)
    jlu(ju0) = jw(k)
    ju0 = ju0 + 1
  END DO
  ! save pointer to beginning of row ii of U
  ju(ii) = ju0
  ! go through elements in U-part of w to determine elements to keep
  nlen = 0
  DO k = 1, lenu - 1
    IF (ABS(w(ii + k)) .GT. ABS(w(ii))*tol) THEN
      nlen = nlen + 1
      w(ii + nlen) = w(ii + k)
      jw(ii + nlen) = jw(ii + k)
    ELSE
      dropsum = dropsum + w(ii + k)
    END IF
  END DO
  ! now update u-matrix
  IF (ju0 + nlen - 1 .GT. iwk) THEN
    ierr = -2
    RETURN
  END IF
  DO k = ii + 1, ii + nlen
    jlu(ju0) = jw(k)
    alu(ju0) = w(k)
    ju0 = ju0 + 1
  END DO
  ! define diagonal element
  w(ii) = w(ii) + alph*dropsum
  ! store inverse of diagonal element of u
  IF (w(ii) .EQ. 0.0) w(ii) = (0.0001 + tol)*tnorm
  alu(ii) = 1.0_DFP/w(ii)
  ! update pointer to beginning of next row of U.
  jlu(ii + 1) = ju0
! end main loop
END DO
ierr = 0
RETURN
! error. Matrix must be wrong.
ierr = -1
RETURN
! insufficient storage in alu/ jlu arrays for  L / U factors
ierr = -2
RETURN
! zero row encountered
ierr = -3
RETURN
END PROCEDURE ILUD

!----------------------------------------------------------------------------
!                                                                       ILUDP
!----------------------------------------------------------------------------

MODULE PROCEDURE ILUDP
INTEGER(I4B) :: k
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: jrow
INTEGER(I4B) :: ju0
INTEGER(I4B) :: ii
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: jpos
INTEGER(I4B) :: nlen
INTEGER(I4B) :: imax
INTEGER(I4B) :: lenu
INTEGER(I4B) :: lenl
INTEGER(I4B) :: jj
INTEGER(I4B) :: icut
REAL(DFP) :: s
REAL(DFP) :: tmp
REAL(DFP) :: tnorm
REAL(DFP) :: xmax
REAL(DFP) :: xmax0
REAL(DFP) :: fact
REAL(DFP) :: t
REAL(DFP) :: dropsum

ju0 = n + 2
jlu(1) = ju0
! integer double pointer array.
DO j = 1, n
  jw(n + j) = 0
  iperm(j) = j
  iperm(n + j) = j
END DO
! beginning of main loop.
DO ii = 1, n
  j1 = ia(ii)
  j2 = ia(ii + 1) - 1
  dropsum = 0.0_DFP
  tnorm = 0.0_DFP
  DO k = j1, j2
    tnorm = tnorm + ABS(a(k))
  END DO
  IF (tnorm .EQ. 0.0) THEN
    ierr = -3
    RETURN
  END IF
  tnorm = tnorm/(j2 - j1 + 1)
  ! unpack L-part and U-part of row of A in arrays  w
  lenu = 1
  lenl = 0
  jw(ii) = ii
  w(ii) = 0.0
  jw(n + ii) = ii
  DO j = j1, j2
    k = iperm(n + ja(j))
    t = a(j)
    IF (k .LT. ii) THEN
      lenl = lenl + 1
      jw(lenl) = k
      w(lenl) = t
      jw(n + k) = lenl
    ELSE IF (k .EQ. ii) THEN
      w(ii) = t
    ELSE
      lenu = lenu + 1
      jpos = ii + lenu - 1
      jw(jpos) = k
      w(jpos) = t
      jw(n + k) = jpos
    END IF
  END DO
  jj = 0
  nlen = 0
  ! eliminate previous rows
  skip_to_160_3: BLOCK
    repeat_from_150_2: DO
      repeat_from_150_1: DO
        jj = jj + 1
        IF (jj .GT. lenl) THEN
          EXIT skip_to_160_3
        END IF
        ! in order to do the elimination in the correct order we must select
        ! the smallest column index among jw(k), k=jj+1, ..., lenl.
        jrow = jw(jj)
        k = jj
        ! determine smallest column index
        DO j = jj + 1, lenl
          IF (jw(j) .LT. jrow) THEN
            jrow = jw(j)
            k = j
          END IF
        END DO
        IF (k .NE. jj) THEN
          ! exchange in jw
          j = jw(jj)
          jw(jj) = jw(k)
          jw(k) = j
          ! exchange in jr
          jw(n + jrow) = jj
          jw(n + j) = k
          ! exchange in w
          s = w(jj)
          w(jj) = w(k)
          w(k) = s
        END IF
        ! zero out element in row by resetting jw(n+jrow) to zero.
        jw(n + jrow) = 0
        ! drop term if small
        IF (ABS(w(jj)) .LE. droptol*tnorm) THEN
          dropsum = dropsum + w(jj)
          CYCLE repeat_from_150_1
        END IF
        EXIT repeat_from_150_1
      END DO repeat_from_150_1
      ! get the multiplier for row to be eliminated: jrow
      fact = w(jj)*alu(jrow)
      ! combine current row and row jrow
      DO k = ju(jrow), jlu(jrow + 1) - 1
        s = fact*alu(k)
        ! new column number
        j = iperm(n + jlu(k))
        jpos = jw(n + j)
        ! if fill-in element is small then disregard:
        IF (j .GE. ii) THEN
          ! dealing with upper part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenu = lenu + 1
            i = ii + lenu - 1
            IF (lenu .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(i) = j
            jw(n + j) = i
            w(i) = -s
          ELSE
            ! no fill-in element
            w(jpos) = w(jpos) - s
          END IF
        ELSE
          ! dealing with lower part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenl = lenl + 1
            IF (lenl .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(lenl) = j
            jw(n + j) = lenl
            w(lenl) = -s
          ELSE
            ! no fill-in element
            w(jpos) = w(jpos) - s
          END IF
        END IF
      END DO
      nlen = nlen + 1
      w(nlen) = fact
      jw(nlen) = jrow
      CYCLE repeat_from_150_2
      EXIT repeat_from_150_2
    END DO repeat_from_150_2
  END BLOCK skip_to_160_3
  CONTINUE
  ! reset double-pointer to zero (U-part)
  DO k = 1, lenu
    jw(n + jw(ii + k - 1)) = 0
  END DO
  ! update L-matrix
  DO k = 1, nlen
    IF (ju0 .GT. iwk) THEN
      ierr = -2
      RETURN
    END IF
    alu(ju0) = w(k)
    jlu(ju0) = iperm(jw(k))
    ju0 = ju0 + 1
  END DO
  ! save pointer to beginning of row ii of U
  ju(ii) = ju0
  ! update u-matrix -- first apply dropping strategy
  nlen = 0
  DO k = 1, lenu - 1
    IF (ABS(w(ii + k)) .GT. tnorm*droptol) THEN
      nlen = nlen + 1
      w(ii + nlen) = w(ii + k)
      jw(ii + nlen) = jw(ii + k)
    ELSE
      dropsum = dropsum + w(ii + k)
    END IF
  END DO
  imax = ii
  xmax = ABS(w(imax))
  xmax0 = xmax
  icut = ii - 1 + mbloc - MOD(ii - 1, mbloc)
  ! determine next pivot
  DO k = ii + 1, ii + nlen
    t = ABS(w(k))
    IF (t .GT. xmax .AND. t*permtol .GT. xmax0 .AND. jw(k) .LE. icut) THEN
      imax = k
      xmax = t
    END IF
  END DO
  ! exchange w's
  tmp = w(ii)
  w(ii) = w(imax)
  w(imax) = tmp
  ! update iperm and reverse iperm
  j = jw(imax)
  i = iperm(ii)
  iperm(ii) = iperm(j)
  iperm(j) = i
  ! reverse iperm
  iperm(n + iperm(ii)) = ii
  iperm(n + iperm(j)) = j
  IF (nlen + ju0 - 1 .GT. iwk) THEN
    ierr = -2
    RETURN
  END IF
  ! copy U-part in original coordinates
  DO k = ii + 1, ii + nlen
    jlu(ju0) = iperm(jw(k))
    alu(ju0) = w(k)
    ju0 = ju0 + 1
  END DO
  ! define diagonal element
  w(ii) = w(ii) + alph*dropsum
  ! store inverse of diagonal element of u
  IF (w(ii) .EQ. 0.0) w(ii) = (1.0e-4_DFP + droptol)*tnorm
  alu(ii) = 1.0_DFP/w(ii)
  ! update pointer to beginning of next row of U.
  jlu(ii + 1) = ju0
! end main loop
END DO
! permute all column indices of LU ...
DO k = jlu(1), jlu(n + 1) - 1
  jlu(k) = iperm(n + jlu(k))
END DO
! ...and of A
DO k = ia(1), ia(n + 1) - 1
  ja(k) = iperm(n + ja(k))
END DO
ierr = 0
RETURN
! error. Matrix must be wrong.
ierr = -1
RETURN
! insufficient storage in arrays alu, jlu to store factors
ierr = -2
RETURN
! zero row encountered
ierr = -3
RETURN
END PROCEDURE ILUDP

!----------------------------------------------------------------------------
!                                                                        ILUK
!----------------------------------------------------------------------------

MODULE PROCEDURE ILUK
INTEGER(I4B) :: ju0
INTEGER(I4B) :: k
INTEGER(I4B) :: j1
INTEGER(I4B) :: j2
INTEGER(I4B) :: j
INTEGER(I4B) :: ii
INTEGER(I4B) :: i
INTEGER(I4B) :: lenl
INTEGER(I4B) :: lenu
INTEGER(I4B) :: jj
INTEGER(I4B) :: jrow
INTEGER(I4B) :: jpos
INTEGER(I4B) :: n2
INTEGER(I4B) :: jlev
REAL(DFP) :: t
REAL(DFP) :: s
REAL(DFP) :: fact

IF (lfil .LT. 0) THEN
  ierr = -4
  RETURN
END IF
! initialize ju0 (points to next element to be added to alu,jlu)
! and pointer array.
n2 = n + n
ju0 = n + 2
jlu(1) = ju0
! initialize nonzero indicator array + levs array
DO j = 1, 2*n
  jw(j) = 0
END DO
! beginning of main loop.
DO ii = 1, n
  j1 = ia(ii)
  j2 = ia(ii + 1) - 1
  ! unpack L-part and U-part of row of A in arrays w
  lenu = 1
  lenl = 0
  jw(ii) = ii
  w(ii) = 0.0
  jw(n + ii) = ii
  DO j = j1, j2
    k = ja(j)
    t = a(j)
    skip_to_170_1: BLOCK
      IF (t .EQ. 0.0) THEN
        EXIT skip_to_170_1
      END IF
      IF (k .LT. ii) THEN
        lenl = lenl + 1
        jw(lenl) = k
        w(lenl) = t
        jw(n2 + lenl) = 0
        jw(n + k) = lenl
      ELSE IF (k .EQ. ii) THEN
        w(ii) = t
        jw(n2 + ii) = 0
      ELSE
        lenu = lenu + 1
        jpos = ii + lenu - 1
        jw(jpos) = k
        w(jpos) = t
        jw(n2 + jpos) = 0
        jw(n + k) = jpos
      END IF
    END BLOCK skip_to_170_1
    CONTINUE
  END DO
  jj = 0
  ! eliminate previous rows
  skip_to_160_4: BLOCK
    repeat_from_150_3: DO
      repeat_from_150_2: DO
        jj = jj + 1
        IF (jj .GT. lenl) THEN
          EXIT skip_to_160_4
        END IF
        ! in order to do the elimination in the correct order we must select
        ! the smallest column index among jw(k), k=jj+1, ..., lenl.
        jrow = jw(jj)
        k = jj
        ! determine smallest column index
        DO j = jj + 1, lenl
          IF (jw(j) .LT. jrow) THEN
            jrow = jw(j)
            k = j
          END IF
        END DO
        IF (k .NE. jj) THEN
          ! exchange in jw
          j = jw(jj)
          jw(jj) = jw(k)
          jw(k) = j
          ! exchange in jw(n+  (pointers/ nonzero indicator).
          jw(n + jrow) = jj
          jw(n + j) = k
          ! exchange in jw(n2+  (levels)
          j = jw(n2 + jj)
          jw(n2 + jj) = jw(n2 + k)
          jw(n2 + k) = j
          ! exchange in w
          s = w(jj)
          w(jj) = w(k)
          w(k) = s
        END IF
        ! zero out element in row by resetting jw(n+jrow) to zero.
        jw(n + jrow) = 0
        ! get the multiplier for row to be eliminated (jrow) + its level
        fact = w(jj)*alu(jrow)
        jlev = jw(n2 + jj)
        IF (jlev .GT. lfil) THEN
          CYCLE repeat_from_150_2
        END IF
        EXIT repeat_from_150_2
      END DO repeat_from_150_2
      ! combine current row and row jrow
      DO k = ju(jrow), jlu(jrow + 1) - 1
        s = fact*alu(k)
        j = jlu(k)
        jpos = jw(n + j)
        IF (j .GE. ii) THEN
          ! dealing with upper part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenu = lenu + 1
            IF (lenu .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            i = ii + lenu - 1
            jw(i) = j
            jw(n + j) = i
            w(i) = -s
            jw(n2 + i) = jlev + levs(k) + 1
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
            jw(n2 + jpos) = MIN(jw(n2 + jpos), jlev + levs(k) + 1)
          END IF
        ELSE
          ! dealing with lower part.
          IF (jpos .EQ. 0) THEN
            ! this is a fill-in element
            lenl = lenl + 1
            IF (lenl .GT. n) THEN
              ierr = -1
              RETURN
            END IF
            jw(lenl) = j
            jw(n + j) = lenl
            w(lenl) = -s
            jw(n2 + lenl) = jlev + levs(k) + 1
          ELSE
            ! this is not a fill-in element
            w(jpos) = w(jpos) - s
            jw(n2 + jpos) = MIN(jw(n2 + jpos), jlev + levs(k) + 1)
          END IF
        END IF
      END DO
      w(jj) = fact
      jw(jj) = jrow
      CYCLE repeat_from_150_3
      EXIT repeat_from_150_3
    END DO repeat_from_150_3
  END BLOCK skip_to_160_4
  CONTINUE
  ! reset double-pointer to zero (U-part)
  DO k = 1, lenu
    jw(n + jw(ii + k - 1)) = 0
  END DO
  ! update l-matrix
  DO k = 1, lenl
    IF (jw(n2 + k) .LE. lfil) THEN
      IF (ju0 .GT. iwk) THEN
        ierr = -2
        RETURN
      END IF
      alu(ju0) = w(k)
      jlu(ju0) = jw(k)
      ju0 = ju0 + 1
    END IF
  END DO
  ! save pointer to beginning of row ii of U
  ju(ii) = ju0
  ! update u-matrix
  DO k = ii + 1, ii + lenu - 1
    IF (jw(n2 + k) .LE. lfil) THEN
      IF (ju0 .GT. iwk) THEN
        ierr = -3
        RETURN
      END IF
      jlu(ju0) = jw(k)
      alu(ju0) = w(k)
      levs(ju0) = jw(n2 + k)
      ju0 = ju0 + 1
    END IF
  END DO
  IF (w(ii) .EQ. 0.0) THEN
    ierr = -5
    RETURN
  END IF
  alu(ii) = 1.0_DFP/w(ii)
  ! update pointer to beginning of next row of U.
  jlu(ii + 1) = ju0
! end main loop
END DO
ierr = 0
RETURN
! error. Matrix must be wrong.
ierr = -1
RETURN
! insufficient storage in L.
ierr = -2
RETURN
! insufficient storage in U.
ierr = -3
RETURN
! illegal lfil entered.
ierr = -4
RETURN
! zero row encountered in A or U.
ierr = -5
RETURN
END PROCEDURE ILUK

!----------------------------------------------------------------------------
!                                                                        ILU0
!----------------------------------------------------------------------------

MODULE PROCEDURE ILU0
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jf
INTEGER(I4B) :: jj
INTEGER(I4B) :: jm
INTEGER(I4B) :: jrow
INTEGER(I4B) :: js
INTEGER(I4B) :: ju0
INTEGER(I4B) :: jw
REAL(DFP) :: tl

ju0 = n + 2
jlu(1) = ju0
! initialize work vector to zero's
DO i = 1, n
  iw(i) = 0
END DO
! main loop
DO ii = 1, n
  js = ju0
  ju(ii) = 0
  ! Without a diagonal element, the row does not fit in alu and jlu
  IF (.NOT. ANY(ja(ia(ii):ia(ii + 1) - 1) .EQ. ii)) THEN
    ierr = ii
    RETURN
  END IF
  ! generating row number ii of L and U.
  DO j = ia(ii), ia(ii + 1) - 1
    ! copy row ii of a, ja, ia into row ii of alu, jlu (L/U) matrix.
    jcol = ja(j)
    IF (jcol .EQ. ii) THEN
      alu(ii) = a(j)
      iw(jcol) = ii
      ju(ii) = ju0
    ELSE
      alu(ju0) = a(j)
      jlu(ju0) = ja(j)
      iw(jcol) = ju0
      ju0 = ju0 + 1
    END IF
  END DO
  jlu(ii + 1) = ju0
  jf = ju0 - 1
  jm = ju(ii) - 1
  ! exit if diagonal element is reached.
  DO j = js, jm
    jrow = jlu(j)
    tl = alu(j)*alu(jrow)
    alu(j) = tl
    ! perform  linear combination
    DO jj = ju(jrow), jlu(jrow + 1) - 1
      jw = iw(jlu(jj))
      IF (jw .NE. 0) alu(jw) = alu(jw) - tl*alu(jj)
    END DO
  END DO
  ! invert  and store diagonal element.
  IF (alu(ii) .EQ. 0.0_DFP) THEN
    ierr = ii
    RETURN
  END IF
  alu(ii) = 1.0_DFP/alu(ii)
  ! reset pointer iw to zero
  iw(ii) = 0
  DO i = js, jf
    iw(jlu(i)) = 0
  END DO
END DO
ierr = 0
RETURN
! zero pivot :
ierr = ii
RETURN
END PROCEDURE ILU0

!----------------------------------------------------------------------------
!                                                                       MILU0
!----------------------------------------------------------------------------

MODULE PROCEDURE MILU0
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jcol
INTEGER(I4B) :: jf
INTEGER(I4B) :: jj
INTEGER(I4B) :: jm
INTEGER(I4B) :: jrow
INTEGER(I4B) :: js
INTEGER(I4B) :: ju0
INTEGER(I4B) :: jw
REAL(DFP) :: s
REAL(DFP) :: tl

ju0 = n + 2
jlu(1) = ju0
! initialize work vector to zero's
DO i = 1, n
  iw(i) = 0
END DO
! main loop
DO ii = 1, n
  js = ju0
  ju(ii) = 0
  ! Without a diagonal element, the row does not fit in alu and jlu
  IF (.NOT. ANY(ja(ia(ii):ia(ii + 1) - 1) .EQ. ii)) THEN
    ierr = ii
    RETURN
  END IF
  ! generating row number ii of L and U.
  DO j = ia(ii), ia(ii + 1) - 1
    ! copy row ii of a, ja, ia into row ii of alu, jlu (L/U) matrix.
    jcol = ja(j)
    IF (jcol .EQ. ii) THEN
      alu(ii) = a(j)
      iw(jcol) = ii
      ju(ii) = ju0
    ELSE
      alu(ju0) = a(j)
      jlu(ju0) = ja(j)
      iw(jcol) = ju0
      ju0 = ju0 + 1
    END IF
  END DO
  jlu(ii + 1) = ju0
  jf = ju0 - 1
  jm = ju(ii) - 1
  ! s accumulates fill-in values
  s = 0.0_DFP
  DO j = js, jm
    jrow = jlu(j)
    tl = alu(j)*alu(jrow)
    alu(j) = tl
    ! perform linear combination
    DO jj = ju(jrow), jlu(jrow + 1) - 1
      jw = iw(jlu(jj))
      IF (jw .NE. 0) THEN
        alu(jw) = alu(jw) - tl*alu(jj)
      ELSE
        s = s + tl*alu(jj)
      END IF
    END DO
  END DO
  ! invert and store diagonal element.
  alu(ii) = alu(ii) - s
  IF (alu(ii) .EQ. 0.0_DFP) THEN
    ierr = ii
    RETURN
  END IF
  alu(ii) = 1.0_DFP/alu(ii)
  ! reset pointer iw to zero
  iw(ii) = 0
  DO i = js, jf
    iw(jlu(i)) = 0
  END DO
END DO
ierr = 0
RETURN
! zero pivot :
ierr = ii
RETURN
END PROCEDURE MILU0

!----------------------------------------------------------------------------
!                                                                    ILUGMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE ILUGMRES
REAL(DFP) :: eps1
LOGICAL(LGT) :: singular
REAL(DFP) :: gam
INTEGER(I4B) :: i
INTEGER(I4B) :: i1
INTEGER(I4B) :: ii
INTEGER(I4B) :: its
INTEGER(I4B) :: j
INTEGER(I4B) :: jj
INTEGER(I4B) :: k
INTEGER(I4B) :: k1
INTEGER(I4B) :: kmax
REAL(DFP) :: ro
REAL(DFP) :: t

PARAMETER(kmax=50)
REAL(DFP) :: hh(kmax + 1, kmax)
REAL(DFP) :: c(kmax)
REAL(DFP) :: s(kmax)
REAL(DFP) :: rs(kmax + 1)
! The array sizes limit the Krylov subspace to kmax vectors.
IF (im .GT. kmax) THEN
  ierr = -2
  RETURN
END IF
singular = .FALSE.
eps1 = 0.0
its = 0
! outer loop starts here..
! compute initial residual vector
CALL CSRMatVec(n, sol, vv(:, 1), aa, ja, ia)
DO j = 1, n
  vv(j, 1) = rhs(j) - vv(j, 1)
END DO
repeat_from_20_4: DO
  ro = NRM2(vv(1:n, 1))
  IF (iout .GT. 0 .AND. its .EQ. 0) THEN
    CALL Display(val=ro, &
                 msg="iteration "//ToString(its)//", residual norm = ", &
                 unitNo=iout)
  END IF
  IF (ro .EQ. 0.0_DFP) THEN
    CONTINUE
    ierr = -1
    RETURN
  END IF
  t = 1.0_DFP/ro
  DO j = 1, n
    vv(j, 1) = vv(j, 1)*t
  END DO
  IF (its .EQ. 0) eps1 = eps*ro
  ! ** initialize 1-st term  of rhs of hessenberg system..
  rs(1) = ro
  i = 0
  repeat_from_4_3: DO
    i = i + 1
    its = its + 1
    i1 = i + 1
    CALL LUSolve(n, vv(:, i), rhs, alu, jlu, ju)
    CALL CSRMatVec(n, rhs, vv(:, i1), aa, ja, ia)
    ! modified gram - schmidt...
    DO j = 1, i
      t = DOT(vv(1:n, j), vv(1:n, i1))
      hh(j, i) = t
      CALL AXPY(X=vv(1:n, j), Y=vv(1:n, i1), A=-t)
    END DO
    t = NRM2(vv(1:n, i1))
    hh(i1, i) = t
    skip_to_58_2: BLOCK
      IF (t .EQ. 0.0_DFP) THEN
        EXIT skip_to_58_2
      END IF
      t = 1.0_DFP/t
      DO k = 1, n
        vv(k, i1) = vv(k, i1)*t
      END DO
    ! done with modified gram schmidt and arnoldi step..
    ! now  update factorization of hh
    END BLOCK skip_to_58_2
    skip_to_121_1: BLOCK
      IF (i .EQ. 1) THEN
        EXIT skip_to_121_1
      END IF
      ! perform previous transformations  on i-th column of h
      DO k = 2, i
        k1 = k - 1
        t = hh(k1, i)
        hh(k1, i) = c(k1)*t + s(k1)*hh(k, i)
        hh(k, i) = -s(k1)*t + c(k1)*hh(k, i)
      END DO
    END BLOCK skip_to_121_1
    gam = SQRT(hh(i, i)**2 + hh(i1, i)**2)
    ! A*M^{-1} is singular on the Krylov subspace if gamma is zero up to
    ! rounding. Leave out this column, because it gives no solution.
    IF (gam .LE. EPSILON(gam)*NORM2(hh(1:i1, i))) THEN
      singular = .TRUE.
      i = i - 1
      EXIT repeat_from_4_3
    END IF
    ! get  next plane rotation
    c(i) = hh(i, i)/gam
    s(i) = hh(i1, i)/gam
    rs(i1) = -s(i)*rs(i)
    rs(i) = c(i)*rs(i)
    ! determine residual norm and test for convergence-
    hh(i, i) = c(i)*hh(i, i) + s(i)*hh(i1, i)
    ro = ABS(rs(i1))
    IF (iout .GT. 0) THEN
      CALL Display(val=ro, &
                   msg="iteration "//ToString(its)//", residual norm = ", &
                   unitNo=iout)
    END IF
    IF (i .LT. im .AND. its .LT. maxits .AND. ro .GT. eps1) THEN
      CYCLE repeat_from_4_3
    END IF
    EXIT repeat_from_4_3
  END DO repeat_from_4_3
  IF (i .EQ. 0) THEN
    ierr = -3
    RETURN
  END IF
  ! now compute solution. first solve upper triangular system.
  rs(i) = rs(i)/hh(i, i)
  DO ii = 2, i
    k = i - ii + 1
    k1 = k + 1
    t = rs(k)
    DO j = k1, i
      t = t - hh(k, j)*rs(j)
    END DO
    rs(k) = t/hh(k, k)
  END DO
  ! form linear combination of v(*,i)'s to get solution
  t = rs(1)
  DO k = 1, n
    rhs(k) = vv(k, 1)*t
  END DO
  DO j = 2, i
    t = rs(j)
    DO k = 1, n
      rhs(k) = rhs(k) + t*vv(k, j)
    END DO
  END DO
  ! call preconditioner.
  CALL LUSolve(n, rhs, rhs, alu, jlu, ju)
  DO k = 1, n
    sol(k) = sol(k) + rhs(k)
  END DO
  IF (singular) THEN
    ierr = -3
    RETURN
  END IF
  ! restart outer loop  when necessary
  IF (ro .LE. eps1) THEN
    ierr = 0
    RETURN
  END IF
  IF (its .GE. maxits) THEN
    ierr = 1
    RETURN
  END IF
  ! else compute residual vector and continue..
  DO j = 1, i
    jj = i1 - j + 1
    rs(jj - 1) = -s(jj - 1)*rs(jj)
    rs(jj) = c(jj - 1)*rs(jj)
  END DO
  ! the first column is scaled apart, because X and Y of AXPY must differ
  vv(1:n, 1) = rs(1)*vv(1:n, 1)
  DO j = 2, i1
    CALL AXPY(X=vv(1:n, j), Y=vv(1:n, 1), A=rs(j))
  END DO
  ! restart outer loop.
  CYCLE repeat_from_20_4
  EXIT repeat_from_20_4
END DO repeat_from_20_4
ierr = 0
RETURN
ierr = 1
RETURN
CONTINUE
ierr = -1
RETURN
END PROCEDURE ILUGMRES

!----------------------------------------------------------------------------
!                                                                     LUSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE LUSolve
INTEGER(I4B) :: i
INTEGER(I4B) :: k

! forward solve
DO i = 1, n
  x(i) = y(i)
  DO k = jlu(i), ju(i) - 1
    x(i) = x(i) - alu(k)*x(jlu(k))
  END DO
END DO
! backward solve.
DO i = n, 1, -1
  DO k = ju(i), jlu(i + 1) - 1
    x(i) = x(i) - alu(k)*x(jlu(k))
  END DO
  x(i) = alu(i)*x(i)
END DO
RETURN
END PROCEDURE LUSolve

!----------------------------------------------------------------------------
!                                                            LUTransposeSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE LUTransposeSolve
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, n
  x(i) = y(i)
END DO
! forward solve (with U^T)
DO i = 1, n
  x(i) = x(i)*alu(i)
  DO k = ju(i), jlu(i + 1) - 1
    x(jlu(k)) = x(jlu(k)) - alu(k)*x(i)
  END DO
END DO
! backward solve (with L^T)
DO i = n, 1, -1
  DO k = jlu(i), ju(i) - 1
    x(jlu(k)) = x(jlu(k)) - alu(k)*x(i)
  END DO
END DO
RETURN
END PROCEDURE LUTransposeSolve

!----------------------------------------------------------------------------
!                                                                  QuickSplit
!----------------------------------------------------------------------------

MODULE PROCEDURE QuickSplit
INTEGER(I4B) :: j
INTEGER(I4B) :: mid
REAL(DFP) :: tmp
REAL(DFP) :: abskey
INTEGER(I4B) :: itmp
INTEGER(I4B) :: first
INTEGER(I4B) :: last

first = 1
last = n
IF (ncut .LT. first .OR. ncut .GT. last) RETURN
! outer loop -- while mid .ne. ncut do
repeat_from_1_1: DO
  mid = first
  abskey = ABS(a(mid))
  DO j = first + 1, last
    IF (ABS(a(j)) .GT. abskey) THEN
      mid = mid + 1
      ! interchange
      tmp = a(mid)
      itmp = ind(mid)
      a(mid) = a(j)
      ind(mid) = ind(j)
      a(j) = tmp
      ind(j) = itmp
    END IF
  END DO
  ! interchange
  tmp = a(mid)
  a(mid) = a(first)
  a(first) = tmp
  itmp = ind(mid)
  ind(mid) = ind(first)
  ind(first) = itmp
  ! test for while loop
  IF (mid .EQ. ncut) RETURN
  IF (mid .GT. ncut) THEN
    last = mid - 1
  ELSE
    first = mid + 1
  END IF
  CYCLE repeat_from_1_1
  EXIT repeat_from_1_1
END DO repeat_from_1_1
RETURN
END PROCEDURE QuickSplit

END SUBMODULE Methods

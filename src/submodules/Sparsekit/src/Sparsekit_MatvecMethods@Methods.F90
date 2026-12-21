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
! date: 1991-11-18
! summary: Matrix-vector products and triangular solves
!
! The interfaces in `Sparsekit_MatvecMethods.F90` document each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_MatvecMethods`

SUBMODULE(Sparsekit_MatvecMethods) Methods
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   CSRMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatVec
REAL(DFP) :: t
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, n
  ! compute the inner product of row i with vector x
  t = 0.0_DFP
  DO k = ia(i), ia(i + 1) - 1
    t = t + a(k)*x(ja(k))
  END DO
  ! store result in y(i)
  y(i) = t
END DO
RETURN
END PROCEDURE CSRMatVec

!----------------------------------------------------------------------------
!                                                                   MSRMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRMatVec
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, n
  y(i) = a(i)*x(i)
END DO
DO i = 1, n
  ! compute the inner product of row i with vector x
  DO k = ja(i), ja(i + 1) - 1
    y(i) = y(i) + a(k)*x(ja(k))
  END DO
END DO
RETURN
END PROCEDURE MSRMatVec

!----------------------------------------------------------------------------
!                                                          CSRTransposeMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRTransposeMatVec
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, n
  y(i) = 0.0
END DO
! loop over the rows
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    y(ja(k)) = y(ja(k)) + x(i)*a(k)
  END DO
END DO
RETURN
END PROCEDURE CSRTransposeMatVec

!----------------------------------------------------------------------------
!                                                      CSRRectTransposeMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRRectTransposeMatVec
INTEGER(I4B) :: i
INTEGER(I4B) :: k

DO i = 1, m
  y(i) = 0.0
END DO
! loop over the rows
DO i = 1, n
  DO k = ia(i), ia(i + 1) - 1
    y(ja(k)) = y(ja(k)) + x(i)*a(k)
  END DO
END DO
RETURN
END PROCEDURE CSRRectTransposeMatVec

!----------------------------------------------------------------------------
!                                                                   ELLMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE ELLMatVec
INTEGER(I4B) :: i
INTEGER(I4B) :: j

DO i = 1, n
  y(i) = 0.0
END DO
DO j = 1, ncol
  DO i = 1, n
    y(i) = y(i) + a(i, j)*x(ja(i, j))
  END DO
END DO
RETURN
END PROCEDURE ELLMatVec

!----------------------------------------------------------------------------
!                                                                   DIAMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE DIAMatVec
INTEGER(I4B) :: j
INTEGER(I4B) :: k
INTEGER(I4B) :: io
INTEGER(I4B) :: i1
INTEGER(I4B) :: i2

DO j = 1, n
  y(j) = 0.0_DFP
END DO
DO j = 1, idiag
  io = ioff(j)
  i1 = max0(1, 1 - io)
  i2 = min0(n, n - io)
  DO k = i1, i2
    y(k) = y(k) + diag(k, j)*x(k + io)
  END DO
END DO
RETURN
END PROCEDURE DIAMatVec

!----------------------------------------------------------------------------
!                                                                   JADMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE JADMatVec
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: k1
INTEGER(I4B) :: nlen
INTEGER(I4B) :: j

DO i = 1, n
  y(i) = 0.0_DFP
END DO
DO ii = 1, jdiag
  k1 = ia(ii) - 1
  nlen = ia(ii + 1) - k1 - 1
  DO j = 1, nlen
    y(j) = y(j) + a(k1 + j)*x(ja(k1 + j))
  END DO
END DO
RETURN
END PROCEDURE JADMatVec

!----------------------------------------------------------------------------
!                                                                   VBRMatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE VBRMatVec
INTEGER(I4B) :: n
INTEGER(I4B) :: i
INTEGER(I4B) :: j
INTEGER(I4B) :: ii
INTEGER(I4B) :: jj
INTEGER(I4B) :: k
INTEGER(I4B) :: istart
INTEGER(I4B) :: istop
REAL(DFP) :: xjj

n = kvstr(nr + 1) - 1
DO i = 1, n
  b(i) = 0.0_DFP
END DO
k = 1
DO i = 1, nr
  istart = kvstr(i)
  istop = kvstr(i + 1) - 1
  DO j = ia(i), ia(i + 1) - 1
    DO jj = kvstc(ja(j)), kvstc(ja(j) + 1) - 1
      xjj = x(jj)
      DO ii = istart, istop
        b(ii) = b(ii) + xjj*a(k)
        k = k + 1
      END DO
    END DO
  END DO
END DO
RETURN
END PROCEDURE VBRMatVec

!----------------------------------------------------------------------------
!                                                           CSRUnitLowerSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRUnitLowerSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

x(1) = y(1)
DO k = 2, n
  t = y(k)
  DO j = ial(k), ial(k + 1) - 1
    t = t - al(j)*x(jal(j))
  END DO
  x(k) = t
END DO
RETURN
END PROCEDURE CSRUnitLowerSolve

!----------------------------------------------------------------------------
!                                                               MSRLowerSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRLowerSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

x(1) = y(1)*al(1)
DO k = 2, n
  t = y(k)
  DO j = jal(k), jal(k + 1) - 1
    t = t - al(j)*x(jal(j))
  END DO
  x(k) = al(k)*t
END DO
RETURN
END PROCEDURE MSRLowerSolve

!----------------------------------------------------------------------------
!                                                           CSCUnitLowerSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCUnitLowerSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

DO k = 1, n
  x(k) = y(k)
END DO
DO k = 1, n - 1
  t = x(k)
  DO j = ial(k), ial(k + 1) - 1
    x(jal(j)) = x(jal(j)) - t*al(j)
  END DO
END DO
RETURN
END PROCEDURE CSCUnitLowerSolve

!----------------------------------------------------------------------------
!                                                               MSCLowerSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE MSCLowerSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

DO k = 1, n
  x(k) = y(k)
END DO
DO k = 1, n
  x(k) = x(k)*al(k)
  t = x(k)
  DO j = jal(k), jal(k + 1) - 1
    x(jal(j)) = x(jal(j)) - t*al(j)
  END DO
END DO
RETURN
END PROCEDURE MSCLowerSolve

!----------------------------------------------------------------------------
!                                                          MSRLevelLowerSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRLevelLowerSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: ii
INTEGER(I4B) :: jrow
INTEGER(I4B) :: i
REAL(DFP) :: t

DO ii = 1, nlev
  ! next loop executes within the same level. PARALLEL loop
  DO i = ilev(ii), ilev(ii + 1) - 1
    jrow = lev(i)
    ! compute inner product of row jrow with x
    t = y(jrow)
    DO k = jal(jrow), jal(jrow + 1) - 1
      t = t - al(k)*x(jal(k))
    END DO
    x(jrow) = t*al(jrow)
  END DO
END DO
RETURN
END PROCEDURE MSRLevelLowerSolve

!----------------------------------------------------------------------------
!                                                           CSRUnitUpperSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRUnitUpperSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

x(n) = y(n)
DO k = n - 1, 1, -1
  t = y(k)
  DO j = iau(k), iau(k + 1) - 1
    t = t - au(j)*x(jau(j))
  END DO
  x(k) = t
END DO
RETURN
END PROCEDURE CSRUnitUpperSolve

!----------------------------------------------------------------------------
!                                                               MSRUpperSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE MSRUpperSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

x(n) = y(n)*au(n)
DO k = n - 1, 1, -1
  t = y(k)
  DO j = jau(k), jau(k + 1) - 1
    t = t - au(j)*x(jau(j))
  END DO
  x(k) = au(k)*t
END DO
RETURN
END PROCEDURE MSRUpperSolve

!----------------------------------------------------------------------------
!                                                           CSCUnitUpperSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE CSCUnitUpperSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

DO k = 1, n
  x(k) = y(k)
END DO
DO k = n, 1, -1
  t = x(k)
  DO j = iau(k), iau(k + 1) - 1
    x(jau(j)) = x(jau(j)) - t*au(j)
  END DO
END DO
RETURN
END PROCEDURE CSCUnitUpperSolve

!----------------------------------------------------------------------------
!                                                               MSCUpperSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE MSCUpperSolve
INTEGER(I4B) :: k
INTEGER(I4B) :: j
REAL(DFP) :: t

DO k = 1, n
  x(k) = y(k)
END DO
DO k = n, 1, -1
  x(k) = x(k)*au(k)
  t = x(k)
  DO j = jau(k), jau(k + 1) - 1
    x(jau(j)) = x(jau(j)) - t*au(j)
  END DO
END DO
RETURN
END PROCEDURE MSCUpperSolve

END SUBMODULE Methods

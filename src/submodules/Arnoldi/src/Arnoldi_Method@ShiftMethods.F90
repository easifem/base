! This program is a part of EASIFEM library
! Copyright (C) 2020-2026 Vikas Sharma, Ph.D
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
! Derived from ARPACK, Copyright (c) 1996-2008 Rice University.
! Developed by D.C. Sorensen, R.B. Lehoucq, C. Yang, and K. Maschhoff.
! See src/modules/Arnoldi/LICENSE for the ARPACK (BSD) license.

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Implementation of the methods on the small matrix

SUBMODULE(Arnoldi_Method) ShiftMethods
USE F77_BLAS, ONLY: F77_AXPY
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_NRM2
USE F77_BLAS, ONLY: F77_SCAL
USE LapackAuxUtility, ONLY: F77_LAHQR
USE LapackAuxUtility, ONLY: F77_LANHS
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_LARF
USE LapackAuxUtility, ONLY: F77_LARFG
USE LapackAuxUtility, ONLY: F77_LARTG
USE LapackAuxUtility, ONLY: F77_TREVC
USE RitzSortUtility, ONLY: SortRitzComplex
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetRitzValues
!----------------------------------------------------------------------------

MODULE PROCEDURE GetRitzValues1
REAL(DFP) :: t(SIZE(ritzr), SIZE(ritzr)), vl(1, 1), work(3 * SIZE(ritzr))
REAL(DFP) :: lastRow(1, SIZE(ritzr))
INTEGER(I4B) :: ii, n, m
LOGICAL(LGT) :: select(1)

! Schur form H = S T S^T, only the last row of S is needed
n = SIZE(ritzr)
t = h
lastRow = 0.0_DFP
lastRow(1, n) = 1.0_DFP
CALL F77_LAHQR(.TRUE._LGT, .TRUE._LGT, n, 1_I4B, n, t, n, ritzr, ritzi, &
               1_I4B, 1_I4B, lastRow, 1_I4B, info)
IF (info .NE. 0) RETURN

! eigenvectors of T
CALL F77_TREVC("R", "A", select, n, t, n, vl, 1_I4B, q, &
               SIZE(q, 1, kind=I4B), n, m, work, info)
IF (info .NE. 0) RETURN
CALL NormalizeVectors(q, ritzi)

! the last component of an eigenvector of H gives the error estimate
CALL F77_GEMV("T", n, n, 1.0_DFP, q, SIZE(q, 1, kind=I4B), lastRow(1, :), &
              1_I4B, 0.0_DFP, work, 1_I4B)
ii = 1
DO WHILE (ii .LE. n)
  IF (ritzi(ii) .EQ. 0.0_DFP) THEN
    bounds(ii) = rnorm * ABS(work(ii))
    ii = ii + 1
  ELSE
    bounds(ii) = rnorm * F77_LAPY2(work(ii), work(ii + 1))
    bounds(ii + 1) = bounds(ii)
    ii = ii + 2
  END IF
END DO
END PROCEDURE GetRitzValues1

!----------------------------------------------------------------------------
!                                                           NormalizeVectors
!----------------------------------------------------------------------------

! Scales the eigenvectors to unit length. A conjugate pair takes two columns.
SUBROUTINE NormalizeVectors(q, ritzi)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: q(:, :)
  !! eigenvectors
  REAL(DFP), INTENT(IN) :: ritzi(:)
  !! imaginary parts of the eigenvalues

  REAL(DFP) :: temp
  INTEGER(I4B) :: ii, n

  n = SIZE(ritzi)
  ii = 1
  DO WHILE (ii .LE. n)
    IF (ritzi(ii) .EQ. 0.0_DFP) THEN
      temp = F77_NRM2(n, q(:, ii), 1_I4B)
      CALL F77_SCAL(n, 1.0_DFP / temp, q(:, ii), 1_I4B)
      ii = ii + 1
    ELSE
      temp = F77_LAPY2(F77_NRM2(n, q(:, ii), 1_I4B), &
                       F77_NRM2(n, q(:, ii + 1), 1_I4B))
      CALL F77_SCAL(n, 1.0_DFP / temp, q(:, ii), 1_I4B)
      CALL F77_SCAL(n, 1.0_DFP / temp, q(:, ii + 1), 1_I4B)
      ii = ii + 2
    END IF
  END DO
END SUBROUTINE NormalizeVectors

!----------------------------------------------------------------------------
!                                                                  GetShifts
!----------------------------------------------------------------------------

MODULE PROCEDURE GetShifts1
INTEGER(I4B) :: n
CHARACTER(2) :: which0

n = kev + np

! A first sort by another key puts conjugate pairs side by side
which0 = which
which0(2:2) = "M"
IF (which(2:2) .EQ. "M") which0(2:2) = "R"
CALL SortRitzComplex(which0, ritzr(1:n), ritzi(1:n), bounds(1:n))
CALL SortRitzComplex(which, ritzr(1:n), ritzi(1:n), bounds(1:n))

! do not split a conjugate pair
IF (ritzr(np + 1) - ritzr(np) .EQ. 0.0_DFP .AND. &
    ritzi(np + 1) + ritzi(np) .EQ. 0.0_DFP) THEN
  np = np - 1
  kev = kev + 1
END IF

IF (PRESENT(shiftr) .AND. PRESENT(shifti)) THEN
  ! Shifts with a large error estimate come first. This reduces the effect
  ! of rounding errors.
  CALL SortRitzComplex("SR", bounds(1:np), ritzr(1:np), ritzi(1:np))
  shiftr(1:np) = ritzr(1:np)
  shifti(1:np) = ritzi(1:np)
END IF
END PROCEDURE GetShifts1

!----------------------------------------------------------------------------
!                                                            GetNumConverged
!----------------------------------------------------------------------------

MODULE PROCEDURE GetNumConverged1
INTEGER(I4B) :: ii
REAL(DFP) :: eps23

eps23 = (0.5_DFP * EPSILON(1.0_DFP))**(2.0_DFP / 3.0_DFP)
ans = 0
DO ii = 1, SIZE(bounds)
  IF (bounds(ii) .LE. &
      tol * MAX(eps23, F77_LAPY2(ritzr(ii), ritzi(ii)))) ans = ans + 1
END DO
END PROCEDURE GetNumConverged1

!----------------------------------------------------------------------------
!                                                                ApplyShifts
!----------------------------------------------------------------------------

MODULE PROCEDURE ApplyShifts1
INTEGER(I4B) :: ii, jj, kplusp, n, np, istart, iend
REAL(DFP) :: work(kev + SIZE(shiftr)), smallNum, tst
LOGICAL(LGT) :: isPair, isPairDone

n = SIZE(resid)
np = SIZE(shiftr)
kplusp = kev + np
smallNum = TINY(1.0_DFP) * (n / EPSILON(1.0_DFP))

q(1:kplusp, 1:kplusp) = 0.0_DFP
DO ii = 1, kplusp
  q(ii, ii) = 1.0_DFP
END DO
IF (np .EQ. 0) RETURN

! chase the bulge of each shift through each block of the matrix
isPairDone = .FALSE.
DO jj = 1, np
  IF (isPairDone) THEN
    ! the second member of a pair was applied together with the first
    isPairDone = .FALSE.
    CYCLE
  END IF
  isPair = ABS(shifti(jj)) .GT. 0.0_DFP
  IF (isPair .AND. jj .EQ. np) THEN
    ! the pair is not complete, keep one more vector instead
    kev = kev + 1
    CYCLE
  END IF
  isPairDone = isPair

  istart = 1
  iend = 0
  DO WHILE (iend .LT. kplusp)
    CALL FindBlockEnd()
    ! a double shift does not change a block of size 2
    IF (isPair) THEN
      IF (istart + 1 .LT. iend) &
        CALL ApplyDoubleShift(shiftr(jj), shifti(jj))
    ELSE IF (istart .LT. iend) THEN
      CALL ApplySingleShift(shiftr(jj))
    END IF
    istart = iend + 1
  END DO
END DO

! make the subdiagonal positive
DO jj = 1, kev
  IF (h(jj + 1, jj) .GE. 0.0_DFP) CYCLE
  h(jj + 1, jj:kplusp) = -h(jj + 1, jj:kplusp)
  ii = MIN(jj + 2, kplusp)
  h(1:ii, jj + 1) = -h(1:ii, jj + 1)
  ii = MIN(jj + np + 1, kplusp)
  q(1:ii, jj + 1) = -q(1:ii, jj + 1)
END DO

! final check for negligible subdiagonal entries
DO ii = 1, kev
  tst = ABS(h(ii, ii)) + ABS(h(ii + 1, ii + 1))
  IF (tst .EQ. 0.0_DFP) &
    tst = F77_LANHS("1", kev, h, SIZE(h, 1, kind=I4B), work)
  IF (h(ii + 1, ii) .LE. MAX(EPSILON(1.0_DFP) * tst, smallNum)) &
    h(ii + 1, ii) = 0.0_DFP
END DO

! V = V Q, for the first kev + 1 columns. Q has zeros below a diagonal, so
! the columns are computed backward and stored at the end of V.
IF (h(kev + 1, kev) .GT. 0.0_DFP) THEN
  CALL F77_GEMV("N", n, kplusp, 1.0_DFP, v, n, q(:, kev + 1), 1_I4B, &
                0.0_DFP, workd(:, 2), 1_I4B)
END IF
DO ii = 1, kev
  CALL F77_GEMV("N", n, kplusp - ii + 1, 1.0_DFP, v, n, &
                q(:, kev - ii + 1), 1_I4B, 0.0_DFP, workd(:, 1), 1_I4B)
  v(:, kplusp - ii + 1) = workd(:, 1)
END DO
DO ii = 1, kev
  v(:, ii) = v(:, kplusp - kev + ii)
END DO
IF (h(kev + 1, kev) .GT. 0.0_DFP) v(:, kev + 1) = workd(:, 2)

! new residual
CALL F77_SCAL(n, q(kplusp, kev), resid, 1_I4B)
IF (h(kev + 1, kev) .GT. 0.0_DFP) THEN
  CALL F77_AXPY(n, h(kev + 1, kev), v(:, kev + 1), 1_I4B, resid, 1_I4B)
END IF

CONTAINS

! Sets iend to the last row of the block that starts at istart. The entry
! after the block is negligible, and it is set to zero.
SUBROUTINE FindBlockEnd()
  REAL(DFP) :: tst0
  DO iend = istart, kplusp - 1
    tst0 = ABS(h(iend, iend)) + ABS(h(iend + 1, iend + 1))
    IF (tst0 .EQ. 0.0_DFP) &
      tst0 = F77_LANHS("1", kplusp - jj + 1, h, SIZE(h, 1, kind=I4B), work)
    IF (ABS(h(iend + 1, iend)) .LE. &
        MAX(EPSILON(1.0_DFP) * tst0, smallNum)) THEN
      h(iend + 1, iend) = 0.0_DFP
      EXIT
    END IF
  END DO
END SUBROUTINE FindBlockEnd

! Chases the bulge of a real shift through rows istart to iend
SUBROUTINE ApplySingleShift(sigma)
  REAL(DFP), INTENT(IN) :: sigma
  !! shift

  REAL(DFP) :: c, s, r, f, g, t
  INTEGER(I4B) :: ii, kk

  f = h(istart, istart) - sigma
  g = h(istart + 1, istart)
  DO ii = istart, iend - 1
    CALL F77_LARTG(f, g, c, s, r)
    IF (ii .GT. istart) THEN
      ! keep the subdiagonal positive
      IF (r .LT. 0.0_DFP) THEN
        r = -r
        c = -c
        s = -s
      END IF
      h(ii, ii - 1) = r
      h(ii + 1, ii - 1) = 0.0_DFP
    END IF

    DO kk = ii, kplusp
      t = c * h(ii, kk) + s * h(ii + 1, kk)
      h(ii + 1, kk) = -s * h(ii, kk) + c * h(ii + 1, kk)
      h(ii, kk) = t
    END DO
    DO kk = 1, MIN(ii + 2, iend)
      t = c * h(kk, ii) + s * h(kk, ii + 1)
      h(kk, ii + 1) = -s * h(kk, ii) + c * h(kk, ii + 1)
      h(kk, ii) = t
    END DO
    DO kk = 1, MIN(ii + jj, kplusp)
      t = c * q(kk, ii) + s * q(kk, ii + 1)
      q(kk, ii + 1) = -s * q(kk, ii) + c * q(kk, ii + 1)
      q(kk, ii) = t
    END DO

    IF (ii .LT. iend - 1) THEN
      f = h(ii + 1, ii)
      g = h(ii + 2, ii)
    END IF
  END DO
END SUBROUTINE ApplySingleShift

! Chases the bulge of a conjugate pair of shifts through rows istart to iend
SUBROUTINE ApplyDoubleShift(sigmar, sigmai)
  REAL(DFP), INTENT(IN) :: sigmar
  !! real part of the shift
  REAL(DFP), INTENT(IN) :: sigmai
  !! imaginary part of the shift

  REAL(DFP) :: s, t, tau, u(3)
  INTEGER(I4B) :: ii, nr, ir

  ! first column of (H - sigma I) (H - conjg(sigma) I)
  s = 2.0_DFP * sigmar
  t = F77_LAPY2(sigmar, sigmai)
  u(1) = (h(istart, istart) * (h(istart, istart) - s) + t * t) / &
         h(istart + 1, istart) + h(istart, istart + 1)
  u(2) = h(istart, istart) + h(istart + 1, istart + 1) - s
  u(3) = h(istart + 2, istart + 1)

  DO ii = istart, iend - 1
    nr = MIN(3, iend - ii + 1)
    CALL F77_LARFG(nr, u(1), u(2:3), 1_I4B, tau)
    IF (ii .GT. istart) THEN
      h(ii, ii - 1) = u(1)
      h(ii + 1, ii - 1) = 0.0_DFP
      IF (ii .LT. iend - 1) h(ii + 2, ii - 1) = 0.0_DFP
    END IF
    u(1) = 1.0_DFP

    ! The sections are copied, so their leading dimension is their own
    ! number of rows
    ir = MIN(ii + 3, iend)
    CALL F77_LARF("L", nr, kplusp - ii + 1, u, 1_I4B, tau, &
                  h(ii:ii + nr - 1, ii:kplusp), nr, work)
    CALL F77_LARF("R", ir, nr, u, 1_I4B, tau, h(1:ir, ii:ii + nr - 1), ir, &
                  work)
    CALL F77_LARF("R", kplusp, nr, u, 1_I4B, tau, &
                  q(1:kplusp, ii:ii + nr - 1), kplusp, work)

    IF (ii .LT. iend - 1) THEN
      u(1) = h(ii + 1, ii)
      u(2) = h(ii + 2, ii)
      IF (ii .LT. iend - 2) u(3) = h(ii + 3, ii)
    END IF
  END DO
END SUBROUTINE ApplyDoubleShift
END PROCEDURE ApplyShifts1

END SUBMODULE ShiftMethods

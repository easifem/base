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

SUBMODULE(ComplexArnoldi_Method) ShiftMethods
USE F77_BLAS, ONLY: F77_AXPY
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_NRM2
USE F77_BLAS, ONLY: F77_SCAL
USE LapackAuxUtility, ONLY: F77_LAHQR
USE LapackAuxUtility, ONLY: F77_LANHS
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_LARTG
USE LapackAuxUtility, ONLY: F77_TREVC
USE RitzSortUtility, ONLY: SortRitzComplex
IMPLICIT NONE

COMPLEX(DFPC), PARAMETER :: one = (1.0_DFP, 0.0_DFP)
COMPLEX(DFPC), PARAMETER :: zero = (0.0_DFP, 0.0_DFP)

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetRitzValues
!----------------------------------------------------------------------------

MODULE PROCEDURE GetRitzValues1
COMPLEX(DFPC) :: t(SIZE(ritz), SIZE(ritz)), vl(1, 1), work(2 * SIZE(ritz))
REAL(DFP) :: rwork(SIZE(ritz)), temp
INTEGER(I4B) :: ii, n, m
LOGICAL(LGT) :: select(1)

! Schur form H = Q T Q^H
n = SIZE(ritz)
t = h
q(1:n, 1:n) = zero
DO ii = 1, n
  q(ii, ii) = one
END DO
CALL F77_LAHQR(.TRUE._LGT, .TRUE._LGT, n, 1_I4B, n, t, n, ritz, 1_I4B, n, &
               q, SIZE(q, 1, kind=I4B), info)
IF (info .NE. 0) RETURN

! eigenvectors of H
CALL F77_TREVC("R", "B", select, n, t, n, vl, 1_I4B, q, &
               SIZE(q, 1, kind=I4B), n, m, work, rwork, info)
IF (info .NE. 0) RETURN
DO ii = 1, n
  temp = F77_NRM2(n, q(:, ii), 1_I4B)
  CALL F77_SCAL(n, 1.0_DFP / temp, q(:, ii), 1_I4B)
END DO

! the last component of an eigenvector gives the error estimate
bounds(1:n) = rnorm * q(n, 1:n)
END PROCEDURE GetRitzValues1

!----------------------------------------------------------------------------
!                                                                  GetShifts
!----------------------------------------------------------------------------

MODULE PROCEDURE GetShifts1
INTEGER(I4B) :: n

n = kev + np
CALL SortRitzComplex(which, ritz(1:n), bounds(1:n))

IF (PRESENT(shifts)) THEN
  ! Shifts with a large error estimate come first. This reduces the effect
  ! of rounding errors.
  CALL SortRitzComplex("SM", bounds(1:np), ritz(1:np))
  shifts(1:np) = ritz(1:np)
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
  IF (F77_LAPY2(REAL(bounds(ii), DFP), AIMAG(bounds(ii))) .LE. tol * &
      MAX(eps23, F77_LAPY2(REAL(ritz(ii), DFP), AIMAG(ritz(ii))))) &
    ans = ans + 1
END DO
END PROCEDURE GetNumConverged1

!----------------------------------------------------------------------------
!                                                                ApplyShifts
!----------------------------------------------------------------------------

MODULE PROCEDURE ApplyShifts1
INTEGER(I4B) :: ii, jj, kplusp, n, np, istart, iend
REAL(DFP) :: work(kev + SIZE(shifts)), smallNum, tst
COMPLEX(DFPC) :: t

n = SIZE(resid)
np = SIZE(shifts)
kplusp = kev + np
smallNum = TINY(1.0_DFP) * (n / EPSILON(1.0_DFP))

q(1:kplusp, 1:kplusp) = zero
DO ii = 1, kplusp
  q(ii, ii) = one
END DO
IF (np .EQ. 0) RETURN

! chase the bulge of each shift through each block of the matrix
DO jj = 1, np
  istart = 1
  iend = 0
  DO WHILE (iend .LT. kplusp)
    CALL FindBlockEnd()
    IF (istart .LT. iend .AND. istart .LE. kev) &
      CALL ApplySingleShift(shifts(jj))
    istart = iend + 1
  END DO
END DO

! make the subdiagonal real and positive
DO jj = 1, kev
  IF (REAL(h(jj + 1, jj), DFP) .GE. 0.0_DFP .AND. &
      AIMAG(h(jj + 1, jj)) .EQ. 0.0_DFP) CYCLE
  t = h(jj + 1, jj) / F77_LAPY2(REAL(h(jj + 1, jj), DFP), &
                                AIMAG(h(jj + 1, jj)))
  h(jj + 1, jj:kplusp) = CONJG(t) * h(jj + 1, jj:kplusp)
  ii = MIN(jj + 2, kplusp)
  h(1:ii, jj + 1) = t * h(1:ii, jj + 1)
  ii = MIN(jj + np + 1, kplusp)
  q(1:ii, jj + 1) = t * q(1:ii, jj + 1)
  h(jj + 1, jj) = CMPLX(REAL(h(jj + 1, jj), DFP), 0.0_DFP, DFPC)
END DO

! final check for negligible subdiagonal entries
DO ii = 1, kev
  tst = Abs1(h(ii, ii)) + Abs1(h(ii + 1, ii + 1))
  IF (tst .EQ. 0.0_DFP) &
    tst = F77_LANHS("1", kev, h, SIZE(h, 1, kind=I4B), work)
  IF (REAL(h(ii + 1, ii), DFP) .LE. MAX(EPSILON(1.0_DFP) * tst, smallNum)) &
    h(ii + 1, ii) = zero
END DO

! V = V Q, for the first kev + 1 columns. Q has zeros below a diagonal, so
! the columns are computed backward and stored at the end of V.
IF (REAL(h(kev + 1, kev), DFP) .GT. 0.0_DFP) THEN
  CALL F77_GEMV("N", n, kplusp, one, v, n, q(:, kev + 1), 1_I4B, &
                zero, workd(:, 2), 1_I4B)
END IF
DO ii = 1, kev
  CALL F77_GEMV("N", n, kplusp - ii + 1, one, v, n, &
                q(:, kev - ii + 1), 1_I4B, zero, workd(:, 1), 1_I4B)
  v(:, kplusp - ii + 1) = workd(:, 1)
END DO
DO ii = 1, kev
  v(:, ii) = v(:, kplusp - kev + ii)
END DO
IF (REAL(h(kev + 1, kev), DFP) .GT. 0.0_DFP) v(:, kev + 1) = workd(:, 2)

! new residual
CALL F77_SCAL(n, q(kplusp, kev), resid, 1_I4B)
IF (REAL(h(kev + 1, kev), DFP) .GT. 0.0_DFP) THEN
  CALL F77_AXPY(n, h(kev + 1, kev), v(:, kev + 1), 1_I4B, resid, 1_I4B)
END IF

CONTAINS

! Sets iend to the last row of the block that starts at istart. The entry
! after the block is negligible, and it is set to zero.
SUBROUTINE FindBlockEnd()
  REAL(DFP) :: tst0
  DO iend = istart, kplusp - 1
    tst0 = Abs1(h(iend, iend)) + Abs1(h(iend + 1, iend + 1))
    IF (tst0 .EQ. 0.0_DFP) &
      tst0 = F77_LANHS("1", kplusp - jj + 1, h, SIZE(h, 1, kind=I4B), work)
    IF (ABS(REAL(h(iend + 1, iend), DFP)) .LE. &
        MAX(EPSILON(1.0_DFP) * tst0, smallNum)) THEN
      h(iend + 1, iend) = zero
      EXIT
    END IF
  END DO
END SUBROUTINE FindBlockEnd

! Chases the bulge of a shift through rows istart to iend
SUBROUTINE ApplySingleShift(sigma)
  COMPLEX(DFPC), INTENT(IN) :: sigma
  !! shift

  COMPLEX(DFPC) :: s, r, f, g, t
  REAL(DFP) :: c
  INTEGER(I4B) :: ii, kk

  f = h(istart, istart) - sigma
  g = h(istart + 1, istart)
  DO ii = istart, iend - 1
    CALL F77_LARTG(f, g, c, s, r)
    IF (ii .GT. istart) THEN
      h(ii, ii - 1) = r
      h(ii + 1, ii - 1) = zero
    END IF

    DO kk = ii, kplusp
      t = c * h(ii, kk) + s * h(ii + 1, kk)
      h(ii + 1, kk) = -CONJG(s) * h(ii, kk) + c * h(ii + 1, kk)
      h(ii, kk) = t
    END DO
    DO kk = 1, MIN(ii + 2, iend)
      t = c * h(kk, ii) + CONJG(s) * h(kk, ii + 1)
      h(kk, ii + 1) = -s * h(kk, ii) + c * h(kk, ii + 1)
      h(kk, ii) = t
    END DO
    DO kk = 1, MIN(ii + jj, kplusp)
      t = c * q(kk, ii) + CONJG(s) * q(kk, ii + 1)
      q(kk, ii + 1) = -s * q(kk, ii) + c * q(kk, ii + 1)
      q(kk, ii) = t
    END DO

    IF (ii .LT. iend - 1) THEN
      f = h(ii + 1, ii)
      g = h(ii + 2, ii)
    END IF
  END DO
END SUBROUTINE ApplySingleShift

! Fast estimate of the magnitude
PURE ELEMENTAL FUNCTION Abs1(x) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: x
  !! number
  REAL(DFP) :: ans
  ans = ABS(REAL(x, DFP)) + ABS(AIMAG(x))
END FUNCTION Abs1
END PROCEDURE ApplyShifts1

END SUBMODULE ShiftMethods

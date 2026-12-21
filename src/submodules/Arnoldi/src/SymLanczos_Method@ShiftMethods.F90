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

SUBMODULE(SymLanczos_Method) ShiftMethods
USE F77_BLAS, ONLY: F77_AXPY
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_SCAL
USE LapackAuxUtility, ONLY: F77_LARTG
USE RitzSortUtility, ONLY: SortRitz
USE SymTridiagUtility, ONLY: SymTridiagEigen
IMPLICIT NONE

REAL(DFP), PARAMETER :: eps = 0.5_DFP * EPSILON(1.0_DFP)
!! relative machine precision

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetRitzValues
!----------------------------------------------------------------------------

MODULE PROCEDURE GetRitzValues1
REAL(DFP) :: work(SIZE(ritz))
INTEGER(I4B) :: n

n = SIZE(ritz)
ritz = h(1:n, 2)
work(1:n - 1) = h(2:n, 1)
CALL SymTridiagEigen(d=ritz, e=work, z=bounds, info=info)
IF (info .NE. 0) RETURN
bounds(1:n) = rnorm * ABS(bounds(1:n))
END PROCEDURE GetRitzValues1

!----------------------------------------------------------------------------
!                                                                  GetShifts
!----------------------------------------------------------------------------

MODULE PROCEDURE GetShifts1
INTEGER(I4B) :: ii, n, half, other
REAL(DFP) :: temp

n = kev + np
IF (which .EQ. "BE") THEN
  ! The wanted values are at both ends. Move those at the low end to the
  ! end of the vector.
  CALL SortRitz("LA", ritz(1:n), bounds(1:n))
  half = kev / 2
  IF (kev .GT. 1) THEN
    DO ii = 1, MIN(half, np)
      other = MAX(half, np) + ii
      temp = ritz(ii)
      ritz(ii) = ritz(other)
      ritz(other) = temp
      temp = bounds(ii)
      bounds(ii) = bounds(other)
      bounds(other) = temp
    END DO
  END IF
ELSE
  CALL SortRitz(which, ritz(1:n), bounds(1:n))
END IF

IF (PRESENT(shifts) .AND. np .GT. 0) THEN
  ! Shifts with a large error bound come first. This reduces the effect of
  ! rounding errors.
  CALL SortRitz("SM", bounds(1:np), ritz(1:np))
  shifts(1:np) = ritz(1:np)
END IF
END PROCEDURE GetShifts1

!----------------------------------------------------------------------------
!                                                            GetNumConverged
!----------------------------------------------------------------------------

MODULE PROCEDURE GetNumConverged1
ans = COUNT(bounds .LE. tol * MAX(eps**(2.0_DFP / 3.0_DFP), ABS(ritz)))
END PROCEDURE GetNumConverged1

!----------------------------------------------------------------------------
!                                                                ApplyShifts
!----------------------------------------------------------------------------

MODULE PROCEDURE ApplyShifts1
INTEGER(I4B) :: ii, jj, kplusp, n, itop, istart, iend
REAL(DFP) :: c, s, r, f, g

n = SIZE(resid)
kplusp = kev + SIZE(shifts)

q(1:kplusp, 1:kplusp) = 0.0_DFP
DO ii = 1, kplusp
  q(ii, ii) = 1.0_DFP
END DO
IF (SIZE(shifts) .EQ. 0) RETURN

! Chase the bulge of each shift through each block of the matrix. The
! blocks before itop have converged already.
itop = 1
DO jj = 1, SIZE(shifts)
  istart = itop
  iend = 0
  DO WHILE (iend .LT. kplusp)
    ! the block ends at the first negligible subdiagonal entry
    DO iend = istart, kplusp - 1
      IF (IsNegligible(iend)) THEN
        h(iend + 1, 1) = 0.0_DFP
        EXIT
      END IF
    END DO

    DO ii = istart, iend - 1
      IF (ii .EQ. istart) THEN
        f = h(ii, 2) - shifts(jj)
        g = h(ii + 1, 1)
        CALL F77_LARTG(f, g, c, s, r)
      ELSE
        f = h(ii, 1)
        g = s * h(ii + 1, 1)
        h(ii + 1, 1) = c * h(ii + 1, 1)
        CALL F77_LARTG(f, g, c, s, r)
        ! keep the subdiagonal positive
        IF (r .LT. 0.0_DFP) THEN
          r = -r
          c = -c
          s = -s
        END IF
        h(ii, 1) = r
      END IF
      CALL Rotate(ii, MIN(ii + jj, kplusp))
    END DO

    IF (h(iend, 1) .LT. 0.0_DFP) THEN
      h(iend, 1) = -h(iend, 1)
      CALL F77_SCAL(kplusp, -1.0_DFP, q(:, iend), 1_I4B)
    END IF
    istart = iend + 1
  END DO

  DO ii = itop, kplusp - 1
    IF (h(ii + 1, 1) .GT. 0.0_DFP) EXIT
    itop = itop + 1
  END DO
END DO

DO ii = itop, kplusp - 1
  IF (IsNegligible(ii)) h(ii + 1, 1) = 0.0_DFP
END DO

! V = V Q, for the first kev + 1 columns. Q has zeros below a diagonal, so
! the columns are computed backward and stored at the end of V.
IF (h(kev + 1, 1) .GT. 0.0_DFP) THEN
  CALL F77_GEMV("N", n, kplusp, 1.0_DFP, v, n, q(:, kev + 1), 1_I4B, &
                0.0_DFP, workd(:, 2), 1_I4B)
END IF
DO ii = 1, kev
  CALL F77_GEMV("N", n, kplusp - ii + 1, 1.0_DFP, v, n, &
                q(:, kev - ii + 1), 1_I4B, 0.0_DFP, workd(:, 1), 1_I4B)
  v(:, kplusp - ii + 1) = workd(:, 1)
END DO
DO ii = 1, kev
  v(:, ii) = v(:, SIZE(shifts) + ii)
END DO
IF (h(kev + 1, 1) .GT. 0.0_DFP) v(:, kev + 1) = workd(:, 2)

! new residual
CALL F77_SCAL(n, q(kplusp, kev), resid, 1_I4B)
IF (h(kev + 1, 1) .GT. 0.0_DFP) THEN
  CALL F77_AXPY(n, h(kev + 1, 1), v(:, kev + 1), 1_I4B, resid, 1_I4B)
END IF

CONTAINS

! True if the subdiagonal entry after row `row` can be set to zero
PURE FUNCTION IsNegligible(row) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: row
  !! row number
  LOGICAL(LGT) :: ans
  ans = h(row + 1, 1) .LE. eps * (ABS(h(row, 2)) + ABS(h(row + 1, 2)))
END FUNCTION IsNegligible

! H = G^T H G and Q = Q G, for the rotation of rows `row` and `row + 1`
SUBROUTINE Rotate(row, nrow)
  INTEGER(I4B), INTENT(IN) :: row
  !! first row of the rotation
  INTEGER(I4B), INTENT(IN) :: nrow
  !! number of rows of Q that are not zero

  REAL(DFP) :: a1, a2, a3, a4
  INTEGER(I4B) :: kk

  a1 = c * h(row, 2) + s * h(row + 1, 1)
  a2 = c * h(row + 1, 1) + s * h(row + 1, 2)
  a3 = c * h(row + 1, 1) - s * h(row, 2)
  a4 = c * h(row + 1, 2) - s * h(row + 1, 1)
  h(row, 2) = c * a1 + s * a2
  h(row + 1, 2) = c * a4 - s * a3
  h(row + 1, 1) = c * a3 + s * a4

  DO kk = 1, nrow
    a1 = c * q(kk, row) + s * q(kk, row + 1)
    q(kk, row + 1) = -s * q(kk, row) + c * q(kk, row + 1)
    q(kk, row) = a1
  END DO
END SUBROUTINE Rotate
END PROCEDURE ApplyShifts1

END SUBMODULE ShiftMethods

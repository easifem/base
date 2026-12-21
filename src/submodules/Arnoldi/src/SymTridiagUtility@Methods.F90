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
! summary: Implementation of the tridiagonal eigenvalue methods

SUBMODULE(SymTridiagUtility) Methods
USE LapackAuxUtility, ONLY: F77_LAEV2
USE LapackAuxUtility, ONLY: F77_LANST
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_LARTG
USE LapackAuxUtility, ONLY: F77_LASCL
USE LapackAuxUtility, ONLY: F77_LASR
IMPLICIT NONE

REAL(DFP), PARAMETER :: eps = 0.5_DFP * EPSILON(1.0_DFP)
!! relative machine precision, as `dlamch('E')`
REAL(DFP), PARAMETER :: eps2 = eps**2
REAL(DFP), PARAMETER :: safeMin = TINY(1.0_DFP)
!! smallest number with a finite inverse, as `dlamch('S')`
INTEGER(I4B), PARAMETER :: maxSweepPerValue = 30

CONTAINS

!----------------------------------------------------------------------------
!                                                            SymTridiagEigen
!----------------------------------------------------------------------------

MODULE PROCEDURE SymTridiagEigen1
REAL(DFP) :: cs(SIZE(d)), sn(SIZE(d))
REAL(DFP) :: anorm, bigNorm, smallNorm, newNorm
INTEGER(I4B) :: n, l, l1, m, lend, first, last, numSweep, maxSweep

info = 0
n = SIZE(d)
IF (n .EQ. 0) RETURN

z(1:n - 1) = 0.0_DFP
z(n) = 1.0_DFP
IF (n .EQ. 1) RETURN

bigNorm = SQRT(1.0_DFP / safeMin) / 3.0_DFP
smallNorm = SQRT(safeMin) / eps2
maxSweep = n * maxSweepPerValue
numSweep = 0
l1 = 1

! The matrix splits into blocks where a subdiagonal entry is negligible.
! Each pass treats one block, first to last.
DO WHILE (l1 .LE. n)
  IF (l1 .GT. 1) e(l1 - 1) = 0.0_DFP
  DO m = l1, n - 1
    IF (ABS(e(m)) .EQ. 0.0_DFP) EXIT
    IF (ABS(e(m)) .LE. (SQRT(ABS(d(m))) * SQRT(ABS(d(m + 1)))) * eps) THEN
      e(m) = 0.0_DFP
      EXIT
    END IF
  END DO

  first = l1
  last = m
  l1 = m + 1
  IF (last .EQ. first) CYCLE

  ! scale the block, so that no square overflows or underflows
  anorm = F77_LANST("I", last - first + 1, d(first:), e(first:))
  IF (anorm .EQ. 0.0_DFP) CYCLE
  newNorm = anorm
  IF (anorm .GT. bigNorm) newNorm = bigNorm
  IF (anorm .LT. smallNorm) newNorm = smallNorm
  CALL ScaleBlock(anorm, newNorm)

  ! start from the end with the smaller diagonal entry
  IF (ABS(d(last)) .LT. ABS(d(first))) THEN
    l = last
    lend = first
    CALL QRSweeps(l, lend, d, e, z, cs, sn, numSweep, maxSweep)
  ELSE
    l = first
    lend = last
    CALL QLSweeps(l, lend, d, e, z, cs, sn, numSweep, maxSweep)
  END IF

  CALL ScaleBlock(newNorm, anorm)

  IF (numSweep .GE. maxSweep) THEN
    info = COUNT(e(1:n - 1) .NE. 0.0_DFP)
    RETURN
  END IF
END DO

CALL SelectionSort(d, z, n)

CONTAINS

SUBROUTINE ScaleBlock(from, to)
  REAL(DFP), INTENT(IN) :: from
  !! current norm
  REAL(DFP), INTENT(IN) :: to
  !! wanted norm
  INTEGER(I4B) :: ierr

  IF (from .EQ. to) RETURN
  CALL F77_LASCL("G", 0_I4B, 0_I4B, from, to, last - first + 1, 1_I4B, &
                 d(first:), n, ierr)
  CALL F77_LASCL("G", 0_I4B, 0_I4B, from, to, last - first, 1_I4B, &
                 e(first:), n, ierr)
END SUBROUTINE ScaleBlock
END PROCEDURE SymTridiagEigen1

!----------------------------------------------------------------------------
!                                                                   QLSweeps
!----------------------------------------------------------------------------

! Finds the eigenvalues of a block from its first row to its last row
SUBROUTINE QLSweeps(l, lend, d, e, z, cs, sn, numSweep, maxSweep)
  INTEGER(I4B), INTENT(INOUT) :: l
  !! current end of the block
  INTEGER(I4B), INTENT(IN) :: lend
  !! other end of the block, `lend` is greater than `l`
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: d(:)
  !! diagonal
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: e(:)
  !! subdiagonal
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: z(:)
  !! last row of the eigenvector matrix
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: cs(:)
  !! workspace for the cosines
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: sn(:)
  !! workspace for the sines
  INTEGER(I4B), INTENT(INOUT) :: numSweep
  !! number of sweeps so far
  INTEGER(I4B), INTENT(IN) :: maxSweep
  !! largest number of sweeps

  INTEGER(I4B) :: ii, m
  REAL(DFP) :: b, c, f, g, p, r, rt1, rt2, s, tst

  DO
    ! find a small subdiagonal entry
    DO m = l, lend - 1
      tst = ABS(e(m))**2
      IF (tst .LE. (eps2 * ABS(d(m))) * ABS(d(m + 1)) + safeMin) EXIT
    END DO
    IF (m .LT. lend) e(m) = 0.0_DFP
    p = d(l)

    IF (m .EQ. l) THEN
      ! one eigenvalue found
      l = l + 1
      IF (l .GT. lend) EXIT
      CYCLE
    END IF

    IF (m .EQ. l + 1) THEN
      ! 2 by 2 block
      CALL F77_LAEV2(d(l), e(l), d(l + 1), rt1, rt2, c, s)
      tst = z(l + 1)
      z(l + 1) = c * tst - s * z(l)
      z(l) = s * tst + c * z(l)
      d(l) = rt1
      d(l + 1) = rt2
      e(l) = 0.0_DFP
      l = l + 2
      IF (l .GT. lend) EXIT
      CYCLE
    END IF

    IF (numSweep .EQ. maxSweep) EXIT
    numSweep = numSweep + 1

    ! shift
    g = (d(l + 1) - p) / (2.0_DFP * e(l))
    r = F77_LAPY2(g, 1.0_DFP)
    g = d(m) - p + (e(l) / (g + SIGN(r, g)))
    s = 1.0_DFP
    c = 1.0_DFP
    p = 0.0_DFP

    DO ii = m - 1, l, -1
      f = s * e(ii)
      b = c * e(ii)
      CALL F77_LARTG(g, f, c, s, r)
      IF (ii .NE. m - 1) e(ii + 1) = r
      g = d(ii + 1) - p
      r = (d(ii) - g) * s + 2.0_DFP * c * b
      p = s * r
      d(ii + 1) = g + p
      g = c * r - b
      cs(ii) = c
      sn(ii) = -s
    END DO
    CALL F77_LASR("R", "V", "B", 1_I4B, m - l + 1, cs(l:), sn(l:), &
                  z(l:), 1_I4B)

    d(l) = d(l) - p
    e(l) = g
  END DO
END SUBROUTINE QLSweeps

!----------------------------------------------------------------------------
!                                                                   QRSweeps
!----------------------------------------------------------------------------

! Finds the eigenvalues of a block from its last row to its first row
SUBROUTINE QRSweeps(l, lend, d, e, z, cs, sn, numSweep, maxSweep)
  INTEGER(I4B), INTENT(INOUT) :: l
  !! current end of the block
  INTEGER(I4B), INTENT(IN) :: lend
  !! other end of the block, `lend` is less than `l`
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: d(:)
  !! diagonal
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: e(:)
  !! subdiagonal
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: z(:)
  !! last row of the eigenvector matrix
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: cs(:)
  !! workspace for the cosines
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: sn(:)
  !! workspace for the sines
  INTEGER(I4B), INTENT(INOUT) :: numSweep
  !! number of sweeps so far
  INTEGER(I4B), INTENT(IN) :: maxSweep
  !! largest number of sweeps

  INTEGER(I4B) :: ii, m
  REAL(DFP) :: b, c, f, g, p, r, rt1, rt2, s, tst

  DO
    ! find a small subdiagonal entry
    DO m = l, lend + 1, -1
      tst = ABS(e(m - 1))**2
      IF (tst .LE. (eps2 * ABS(d(m))) * ABS(d(m - 1)) + safeMin) EXIT
    END DO
    IF (m .GT. lend) e(m - 1) = 0.0_DFP
    p = d(l)

    IF (m .EQ. l) THEN
      ! one eigenvalue found
      l = l - 1
      IF (l .LT. lend) EXIT
      CYCLE
    END IF

    IF (m .EQ. l - 1) THEN
      ! 2 by 2 block
      CALL F77_LAEV2(d(l - 1), e(l - 1), d(l), rt1, rt2, c, s)
      tst = z(l)
      z(l) = c * tst - s * z(l - 1)
      z(l - 1) = s * tst + c * z(l - 1)
      d(l - 1) = rt1
      d(l) = rt2
      e(l - 1) = 0.0_DFP
      l = l - 2
      IF (l .LT. lend) EXIT
      CYCLE
    END IF

    IF (numSweep .EQ. maxSweep) EXIT
    numSweep = numSweep + 1

    ! shift
    g = (d(l - 1) - p) / (2.0_DFP * e(l - 1))
    r = F77_LAPY2(g, 1.0_DFP)
    g = d(m) - p + (e(l - 1) / (g + SIGN(r, g)))
    s = 1.0_DFP
    c = 1.0_DFP
    p = 0.0_DFP

    DO ii = m, l - 1
      f = s * e(ii)
      b = c * e(ii)
      CALL F77_LARTG(g, f, c, s, r)
      IF (ii .NE. m) e(ii - 1) = r
      g = d(ii) - p
      r = (d(ii + 1) - g) * s + 2.0_DFP * c * b
      p = s * r
      d(ii) = g + p
      g = c * r - b
      cs(ii) = c
      sn(ii) = s
    END DO
    CALL F77_LASR("R", "V", "F", 1_I4B, l - m + 1, cs(m:), sn(m:), &
                  z(m:), 1_I4B)

    d(l) = d(l) - p
    e(l - 1) = g
  END DO
END SUBROUTINE QRSweeps

!----------------------------------------------------------------------------
!                                                              SelectionSort
!----------------------------------------------------------------------------

! Sorts the eigenvalues into ascending order with few swaps
PURE SUBROUTINE SelectionSort(d, z, n)
  REAL(DFP), INTENT(INOUT) :: d(:)
  !! eigenvalues
  REAL(DFP), INTENT(INOUT) :: z(:)
  !! values that move together with `d`
  INTEGER(I4B), INTENT(IN) :: n
  !! number of eigenvalues

  INTEGER(I4B) :: ii, jj, kk
  REAL(DFP) :: p

  DO ii = 1, n - 1
    kk = ii
    p = d(ii)
    DO jj = ii + 1, n
      IF (d(jj) .LT. p) THEN
        kk = jj
        p = d(jj)
      END IF
    END DO
    IF (kk .NE. ii) THEN
      d(kk) = d(ii)
      d(ii) = p
      p = z(kk)
      z(kk) = z(ii)
      z(ii) = p
    END IF
  END DO
END SUBROUTINE SelectionSort

END SUBMODULE Methods

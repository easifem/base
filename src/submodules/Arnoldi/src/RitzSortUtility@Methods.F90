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
! summary: Implementation of the sorting methods

SUBMODULE(RitzSortUtility) Methods
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LapackAuxUtility, ONLY: F77_LAPY2
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   SortRitz
!----------------------------------------------------------------------------

MODULE PROCEDURE SortRitz1
CALL ShellSort(which=which, x1=x1, x2=x2)
END PROCEDURE SortRitz1

!----------------------------------------------------------------------------
!                                                            SortRitzVectors
!----------------------------------------------------------------------------

MODULE PROCEDURE SortRitzVectors1
CALL ShellSort(which=which, x1=x, vec=vec)
END PROCEDURE SortRitzVectors1

!----------------------------------------------------------------------------
!                                                            SortRitzComplex
!----------------------------------------------------------------------------

MODULE PROCEDURE SortRitzComplex1
INTEGER(I4B) :: ii, jj, gap, n
LOGICAL(LGT) :: isIncreasing

SELECT CASE (which)
CASE ("LM", "SM", "LR", "SR", "LI", "SI")
  isIncreasing = which(1:1) .EQ. "L"
CASE DEFAULT
  RETURN
END SELECT

n = SIZE(xr)
gap = n / 2

DO WHILE (gap .GT. 0)
  DO ii = gap + 1, n
    sift: DO jj = ii - gap, 1, -gap
      IF (.NOT. IsMisplaced(GetSortKey1(which, xr(jj), xi(jj)), &
                            GetSortKey1(which, xr(jj + gap), xi(jj + gap)), &
                            .FALSE., isIncreasing)) EXIT sift
      CALL SwapEntries(xr, jj, jj + gap)
      CALL SwapEntries(xi, jj, jj + gap)
      CALL SwapEntries(y, jj, jj + gap)
    END DO sift
  END DO
  gap = gap / 2
END DO

CONTAINS

! Number that decides the order of a complex value
PURE FUNCTION GetSortKey1(which, xr, xi) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: which
  !! order
  REAL(DFP), INTENT(IN) :: xr
  !! real part
  REAL(DFP), INTENT(IN) :: xi
  !! imaginary part
  REAL(DFP) :: ans

  SELECT CASE (which(2:2))
  CASE ("M")
    ans = F77_LAPY2(xr, xi)
  CASE ("R")
    ans = xr
  CASE DEFAULT
    ans = ABS(xi)
  END SELECT
END FUNCTION GetSortKey1
END PROCEDURE SortRitzComplex1

!----------------------------------------------------------------------------
!                                                            SortRitzComplex
!----------------------------------------------------------------------------

MODULE PROCEDURE SortRitzComplex2
COMPLEX(DFPC) :: temp
INTEGER(I4B) :: ii, jj, gap, n
LOGICAL(LGT) :: isIncreasing

SELECT CASE (which)
CASE ("LM", "SM", "LR", "SR", "LI", "SI")
  isIncreasing = which(1:1) .EQ. "L"
CASE DEFAULT
  RETURN
END SELECT

n = SIZE(x)
gap = n / 2

DO WHILE (gap .GT. 0)
  DO ii = gap + 1, n
    sift: DO jj = ii - gap, 1, -gap
      IF (.NOT. IsMisplaced(GetSortKey2(which, x(jj)), &
                            GetSortKey2(which, x(jj + gap)), &
                            .FALSE., isIncreasing)) EXIT sift
      temp = x(jj)
      x(jj) = x(jj + gap)
      x(jj + gap) = temp
      temp = y(jj)
      y(jj) = y(jj + gap)
      y(jj + gap) = temp
    END DO sift
  END DO
  gap = gap / 2
END DO

CONTAINS

! Number that decides the order of a complex value
PURE FUNCTION GetSortKey2(which, x) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: which
  !! order
  COMPLEX(DFPC), INTENT(IN) :: x
  !! value
  REAL(DFP) :: ans

  SELECT CASE (which(2:2))
  CASE ("M")
    ans = F77_LAPY2(REAL(x, DFP), AIMAG(x))
  CASE ("R")
    ans = REAL(x, DFP)
  CASE DEFAULT
    ans = AIMAG(x)
  END SELECT
END FUNCTION GetSortKey2
END PROCEDURE SortRitzComplex2

!----------------------------------------------------------------------------
!                                                                  ShellSort
!----------------------------------------------------------------------------

! Sorts `x1`, and moves the entries of `x2` and the columns of `vec` along.
! The gaps and the strict comparison are those of ARPACK, so that ties are
! resolved in the same way.
PURE SUBROUTINE ShellSort(which, x1, x2, vec)
  CHARACTER(*), INTENT(IN) :: which
  !! order: `"LM"`, `"SM"`, `"LA"` or `"SA"`
  REAL(DFP), INTENT(INOUT) :: x1(:)
  !! values to sort
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: x2(:)
  !! values that move together with `x1`
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: vec(:, :)
  !! matrix whose columns move together with `x1`

  INTEGER(I4B) :: ii, jj, gap, n
  LOGICAL(LGT) :: isMagnitude, isIncreasing, isX2, isVec

  SELECT CASE (which)
  CASE ("LM", "SM", "LA", "SA")
    isMagnitude = which(2:2) .EQ. "M"
    isIncreasing = which(1:1) .EQ. "L"
  CASE DEFAULT
    RETURN
  END SELECT

  isX2 = PRESENT(x2)
  isVec = PRESENT(vec)
  n = SIZE(x1)
  gap = n / 2

  DO WHILE (gap .GT. 0)
    DO ii = gap + 1, n
      sift: DO jj = ii - gap, 1, -gap
        IF (.NOT. IsMisplaced(x1(jj), x1(jj + gap), isMagnitude, &
                              isIncreasing)) EXIT sift
        CALL SwapEntries(x1, jj, jj + gap)
        IF (isX2) CALL SwapEntries(x2, jj, jj + gap)
        IF (isVec) CALL SwapColumns(vec, jj, jj + gap)
      END DO sift
    END DO
    gap = gap / 2
  END DO
END SUBROUTINE ShellSort

!----------------------------------------------------------------------------
!                                                                IsMisplaced
!----------------------------------------------------------------------------

! True if `a`, which stands before `b`, should come after it
PURE FUNCTION IsMisplaced(a, b, isMagnitude, isIncreasing) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a
  !! entry that stands first
  REAL(DFP), INTENT(IN) :: b
  !! entry that stands second
  LOGICAL(LGT), INTENT(IN) :: isMagnitude
  !! compare magnitudes instead of algebraic values
  LOGICAL(LGT), INTENT(IN) :: isIncreasing
  !! the wanted order is increasing
  LOGICAL(LGT) :: ans

  REAL(DFP) :: a0, b0

  a0 = a
  b0 = b
  IF (isMagnitude) THEN
    a0 = ABS(a)
    b0 = ABS(b)
  END IF

  IF (isIncreasing) THEN
    ans = a0 .GT. b0
  ELSE
    ans = a0 .LT. b0
  END IF
END FUNCTION IsMisplaced

!----------------------------------------------------------------------------
!                                                                SwapEntries
!----------------------------------------------------------------------------

PURE SUBROUTINE SwapEntries(x, ii, jj)
  REAL(DFP), INTENT(INOUT) :: x(:)
  !! vector to change
  INTEGER(I4B), INTENT(IN) :: ii
  !! first entry
  INTEGER(I4B), INTENT(IN) :: jj
  !! second entry

  REAL(DFP) :: temp

  temp = x(ii)
  x(ii) = x(jj)
  x(jj) = temp
END SUBROUTINE SwapEntries

!----------------------------------------------------------------------------
!                                                                SwapColumns
!----------------------------------------------------------------------------

PURE SUBROUTINE SwapColumns(vec, ii, jj)
  REAL(DFP), INTENT(INOUT) :: vec(:, :)
  !! matrix to change
  INTEGER(I4B), INTENT(IN) :: ii
  !! first column
  INTEGER(I4B), INTENT(IN) :: jj
  !! second column

  REAL(DFP) :: temp
  INTEGER(I4B) :: kk

  DO kk = 1, SIZE(vec, 1)
    temp = vec(kk, ii)
    vec(kk, ii) = vec(kk, jj)
    vec(kk, jj) = temp
  END DO
END SUBROUTINE SwapColumns

END SUBMODULE Methods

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
! summary: Implementation of the eigenvalue extraction

SUBMODULE(SymLanczos_Method) EigenMethods
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE F77_BLAS, ONLY: F77_GER
USE F77_BLAS, ONLY: F77_NRM2
USE InputUtility, ONLY: Input
USE LapackAuxUtility, ONLY: F77_GEQR2
USE LapackAuxUtility, ONLY: F77_ORM2R
USE LapackAuxUtility, ONLY: F77_STEQR
USE RitzSortUtility, ONLY: SortRitz
USE RitzSortUtility, ONLY: SortRitzVectors
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetEigenPairs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEigenPairs1
INTEGER(I4B) :: jj, n, ncv, nconv, ierr
REAL(DFP) :: sigma0, bnorm, eps23
REAL(DFP) :: theta(obj%ncv), lambda(obj%ncv), err(obj%ncv), tau(obj%ncv)
REAL(DFP) :: work(2 * obj%ncv), lastRow(obj%ncv, 1)
LOGICAL(LGT) :: isVec, isSelected(obj%ncv)

info = 0
nconv = obj%numConverged
isVec = PRESENT(z)
IF (obj%info .LT. 0 .OR. obj%task .NE. opt%done) info = -14
IF (.NOT. ALLOCATED(obj%v)) info = -14
IF (info .NE. 0) RETURN
IF (nconv .EQ. 0) RETURN

IF (SIZE(d) .LT. nconv) info = -19
IF (PRESENT(bounds)) THEN
  IF (SIZE(bounds) .LT. nconv) info = -19
END IF
IF (isVec) THEN
  IF (SIZE(z, 1) .NE. obj%n .OR. SIZE(z, 2) .LT. nconv) info = -19
  IF (obj%isBasisLost) info = -18
END IF
IF (info .NE. 0) RETURN

n = obj%n
ncv = obj%ncv
sigma0 = Input(option=sigma, default=0.0_DFP)
eps23 = (0.5_DFP * EPSILON(1.0_DFP))**(2.0_DFP / 3.0_DFP)
bnorm = obj%rnorm
IF (obj%isGeneralized) bnorm = F77_NRM2(n, obj%workd(:, 1), 1_I4B)

IF (isVec) THEN
  CALL SelectConverged(isSelected)
  IF (COUNT(isSelected) .NE. nconv) THEN
    info = -17
    RETURN
  END IF

  ! eigenvectors of the tridiagonal matrix
  err(1:ncv - 1) = obj%h(2:ncv, 1)
  theta = obj%h(:, 2)
  CALL F77_STEQR("I", ncv, theta, err, obj%q, ncv, work, ierr)
  IF (ierr .NE. 0) THEN
    info = -8
    RETURN
  END IF
  CALL MoveSelectedFirst(isSelected)
ELSE
  theta = obj%ritz
  err = obj%bounds
END IF

! eigenvalues of the original problem
lambda = theta
SELECT CASE (obj%mode)
CASE (3)
  lambda = 1.0_DFP / theta + sigma0
CASE (4)
  lambda = sigma0 * theta / (theta - 1.0_DFP)
CASE (5)
  lambda = sigma0 * (theta + 1.0_DFP) / (theta - 1.0_DFP)
END SELECT
d(1:nconv) = lambda(1:nconv)

! ascending order
IF (obj%mode .GT. 2) CALL SortRitz("LA", lambda(1:nconv), theta)
IF (isVec) THEN
  CALL SortRitzVectors("LA", d(1:nconv), obj%q)
ELSE
  IF (obj%mode .GT. 2) err = err * (bnorm / obj%rnorm)
  CALL SortRitz("LA", d(1:nconv), err)
END IF

IF (isVec) THEN
  ! Ritz vectors V Q, computed in place with the QR factorization of Q
  CALL F77_GEQR2(ncv, nconv, obj%q, ncv, tau, work, ierr)
  obj%isBasisLost = .TRUE.
  CALL F77_ORM2R("R", "N", n, ncv, nconv, obj%q, ncv, tau, obj%v, n, &
                 obj%workd(:, 2), ierr)
  DO jj = 1, nconv
    z(:, jj) = obj%v(:, jj)
  END DO

  ! last row of the eigenvector matrix, it gives the error estimates
  lastRow = 0.0_DFP
  lastRow(ncv, 1) = 1.0_DFP
  CALL F77_ORM2R("L", "T", ncv, 1_I4B, nconv, obj%q, ncv, tau, lastRow, &
                 ncv, work, ierr)
  err = lastRow(:, 1)

  SELECT CASE (obj%mode)
  CASE (3)
    err = ABS(bnorm * err) / theta**2
  CASE (4)
    err = sigma0 * ABS(bnorm * err) / (theta - 1.0_DFP)**2
  CASE (5)
    err = ABS(bnorm * err / theta * (theta - 1.0_DFP))
  CASE DEFAULT
    err = obj%rnorm * ABS(err)
  END SELECT

  ! one step of purification: it removes the part of the vectors in the
  ! null space of B
  IF (obj%mode .GT. 2) THEN
    IF (obj%mode .EQ. 4) THEN
      work(1:nconv) = lastRow(1:nconv, 1) / (theta(1:nconv) - 1.0_DFP)
    ELSE
      work(1:nconv) = lastRow(1:nconv, 1) / theta(1:nconv)
    END IF
    CALL F77_GER(n, nconv, 1.0_DFP, obj%resid, 1_I4B, work, 1_I4B, z, n)
  END IF
END IF

IF (PRESENT(bounds)) bounds(1:nconv) = err(1:nconv)

CONTAINS

! Marks the converged values among the eigenvalues of the matrix
SUBROUTINE SelectConverged(isSelected)
  LOGICAL(LGT), INTENT(OUT) :: isSelected(:)
  !! true for the converged values, in the order of the eigenvalues
  REAL(DFP) :: ritz(SIZE(isSelected)), position(SIZE(isSelected))
  INTEGER(I4B) :: ii, jj, numFound

  ritz = obj%ritz0
  position = [(REAL(ii, DFP), ii=1, SIZE(isSelected))]
  CALL GetShifts(which=obj%which, kev=obj%nev, np=ncv - obj%nev, &
                 ritz=ritz, bounds=position)
  isSelected = .FALSE.
  numFound = 0
  DO ii = ncv, 1, -1
    IF (numFound .EQ. nconv) EXIT
    jj = NINT(position(ii))
    IF (obj%bounds0(jj) .LE. obj%tol * MAX(eps23, ABS(ritz(ii)))) THEN
      isSelected(jj) = .TRUE.
      numFound = numFound + 1
    END IF
  END DO
END SUBROUTINE SelectConverged

! Moves the selected values and vectors to the first positions
SUBROUTINE MoveSelectedFirst(isSelected)
  LOGICAL(LGT), INTENT(IN) :: isSelected(:)
  !! true for the converged values
  INTEGER(I4B) :: left, right
  REAL(DFP) :: temp, column(ncv)

  IF (ALL(isSelected(1:nconv))) RETURN
  left = 1
  right = ncv
  DO WHILE (left .LT. right)
    IF (isSelected(left)) THEN
      left = left + 1
    ELSE IF (.NOT. isSelected(right)) THEN
      right = right - 1
    ELSE
      temp = theta(left)
      theta(left) = theta(right)
      theta(right) = temp
      column = obj%q(:, left)
      obj%q(:, left) = obj%q(:, right)
      obj%q(:, right) = column
      left = left + 1
      right = right - 1
    END IF
  END DO
END SUBROUTINE MoveSelectedFirst
END PROCEDURE obj_GetEigenPairs1

END SUBMODULE EigenMethods

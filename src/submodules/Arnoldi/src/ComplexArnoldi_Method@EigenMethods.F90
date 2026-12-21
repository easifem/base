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

SUBMODULE(ComplexArnoldi_Method) EigenMethods
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE F77_BLAS, ONLY: F77_GERU
USE F77_BLAS, ONLY: F77_NRM2
USE F77_BLAS, ONLY: F77_SCAL
USE F77_BLAS, ONLY: F77_TRMM
USE LapackAuxUtility, ONLY: F77_GEQR2
USE LapackAuxUtility, ONLY: F77_LAHQR
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_ORM2R
USE LapackAuxUtility, ONLY: F77_TREVC
USE LapackAuxUtility, ONLY: F77_TRSEN
IMPLICIT NONE

COMPLEX(DFPC), PARAMETER :: one = (1.0_DFP, 0.0_DFP)
COMPLEX(DFPC), PARAMETER :: zero = (0.0_DFP, 0.0_DFP)

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetEigenPairs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEigenPairs1
INTEGER(I4B) :: jj, n, ncv, nconv, numFirst, ierr
COMPLEX(DFPC) :: sigma0
COMPLEX(DFPC) :: theta(obj%ncv), err(obj%ncv), tau(obj%ncv)
COMPLEX(DFPC) :: work(2 * obj%ncv), vl(1, 1)
COMPLEX(DFPC) :: t(obj%ncv, obj%ncv), s(obj%ncv, obj%ncv)
REAL(DFP) :: rwork(obj%ncv), temp, cond, sep
LOGICAL(LGT) :: isVec, isSelected(obj%ncv)

info = 0
nconv = obj%numConverged
isVec = PRESENT(z)
IF (obj%info .LT. 0 .OR. obj%task .NE. opt%done .OR. nconv .LE. 0) info = -14
IF (.NOT. ALLOCATED(obj%v)) info = -14
IF (info .NE. 0) RETURN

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
sigma0 = zero
IF (PRESENT(sigma)) sigma0 = sigma

IF (isVec) THEN
  CALL SelectConverged(isSelected)
  IF (COUNT(isSelected) .NE. nconv) THEN
    info = -15
    RETURN
  END IF

  ! Schur form H = S T S^H
  t = obj%h
  t(3, 1) = zero
  s = zero
  DO jj = 1, ncv
    s(jj, jj) = one
  END DO
  CALL F77_LAHQR(.TRUE._LGT, .TRUE._LGT, ncv, 1_I4B, ncv, t, ncv, &
                 theta, 1_I4B, ncv, s, ncv, ierr)
  IF (ierr .NE. 0) THEN
    info = -8
    RETURN
  END IF

  ! converged values first
  IF (ANY(isSelected(nconv + 1:))) THEN
    CALL F77_TRSEN("N", "V", isSelected, ncv, t, ncv, s, ncv, &
                   theta, numFirst, cond, sep, work, ncv, ierr)
    nconv = MIN(nconv, numFirst)
    IF (ierr .EQ. 1) THEN
      info = 1
      RETURN
    END IF
  END IF
  err = s(ncv, :)

  ! Schur vectors V S, computed in place with the QR factorization of S
  CALL F77_GEQR2(ncv, nconv, s, ncv, tau, work, ierr)
  obj%isBasisLost = .TRUE.
  CALL F77_ORM2R("R", "N", n, ncv, nconv, s, ncv, tau, obj%v, n, &
                 obj%workd(:, 2), ierr)
  DO jj = 1, nconv
    z(:, jj) = obj%v(:, jj)
  END DO
  ! the QR factorization may change the sign of a vector
  DO jj = 1, nconv
    IF (REAL(s(jj, jj), DFP) .LT. 0.0_DFP) THEN
      t(jj, 1:nconv) = -t(jj, 1:nconv)
      t(1:nconv, jj) = -t(1:nconv, jj)
    END IF
  END DO

  ! eigenvectors of T
  isSelected = .FALSE.
  isSelected(1:nconv) = .TRUE.
  CALL F77_TREVC("R", "S", isSelected, ncv, t, ncv, vl, 1_I4B, s, ncv, ncv, &
                 numFirst, work, rwork, ierr)
  IF (ierr .NE. 0) THEN
    info = -9
    RETURN
  END IF
  DO jj = 1, nconv
    temp = F77_NRM2(ncv, s(:, jj), 1_I4B)
    CALL F77_SCAL(ncv, 1.0_DFP / temp, s(:, jj), 1_I4B)
    ! last component of the eigenvector of H; T is triangular
    work(jj) = DOT_PRODUCT(err(1:jj), s(1:jj, jj))
  END DO
  err(1:nconv) = obj%rnorm * work(1:nconv)

  ! eigenvectors of the problem
  CALL F77_TRMM("R", "U", "N", "N", n, nconv, one, s, ncv, z, n)
ELSE
  theta(1:nconv) = obj%ritz(1:nconv)
  err(1:nconv) = obj%bounds(1:nconv)
END IF

d(1:nconv) = theta(1:nconv)
IF (obj%mode .EQ. 3) THEN
  err(1:nconv) = err(1:nconv) / theta(1:nconv) / theta(1:nconv)
  d(1:nconv) = one / theta(1:nconv) + sigma0

  IF (isVec) THEN
    ! one step of purification: it removes the part of the vectors in the
    ! null space of B
    DO jj = 1, nconv
      IF (theta(jj) .NE. zero) work(jj) = s(ncv, jj) / theta(jj)
    END DO
    CALL F77_GERU(n, nconv, one, obj%resid, 1_I4B, work, 1_I4B, z, n)
  END IF
END IF

IF (PRESENT(bounds)) bounds(1:nconv) = ABS(err(1:nconv))
obj%numConverged = nconv

CONTAINS

! Marks the converged values among the eigenvalues of the matrix
SUBROUTINE SelectConverged(isSelected)
  LOGICAL(LGT), INTENT(OUT) :: isSelected(:)
  !! true for the converged values, in the order of the eigenvalues
  COMPLEX(DFPC) :: ritz(ncv), position(ncv)
  REAL(DFP) :: eps23
  INTEGER(I4B) :: ii, jj, numFound, kev, np

  eps23 = (0.5_DFP * EPSILON(1.0_DFP))**(2.0_DFP / 3.0_DFP)
  ritz = obj%ritz0
  position = [(CMPLX(ii, 0, DFPC), ii=1, ncv)]
  kev = obj%nev
  np = ncv - obj%nev
  CALL GetShifts(which=obj%which, kev=kev, np=np, ritz=ritz, &
                 bounds=position)
  isSelected = .FALSE.
  numFound = 0
  DO ii = ncv, 1, -1
    IF (numFound .EQ. nconv) EXIT
    jj = NINT(REAL(position(ii), DFP))
    IF (Magnitude(obj%bounds0(jj)) .LE. &
        obj%tol * MAX(eps23, Magnitude(ritz(ii)))) THEN
      isSelected(jj) = .TRUE.
      numFound = numFound + 1
    END IF
  END DO
END SUBROUTINE SelectConverged

! Magnitude, computed as in ARPACK
PURE FUNCTION Magnitude(x) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: x
  !! number
  REAL(DFP) :: ans
  ans = F77_LAPY2(REAL(x, DFP), AIMAG(x))
END FUNCTION Magnitude
END PROCEDURE obj_GetEigenPairs1

END SUBMODULE EigenMethods

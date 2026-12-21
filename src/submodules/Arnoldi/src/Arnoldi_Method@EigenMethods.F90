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

SUBMODULE(Arnoldi_Method) EigenMethods
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_GER
USE F77_BLAS, ONLY: F77_NRM2
USE F77_BLAS, ONLY: F77_SCAL
USE F77_BLAS, ONLY: F77_TRMM
USE InputUtility, ONLY: Input
USE LapackAuxUtility, ONLY: F77_GEQR2
USE LapackAuxUtility, ONLY: F77_LAHQR
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_ORM2R
USE LapackAuxUtility, ONLY: F77_TREVC
USE LapackAuxUtility, ONLY: F77_TRSEN
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetEigenPairs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetEigenPairs1
INTEGER(I4B) :: jj, n, ncv, nconv, numFirst, ierr, iwork(1)
REAL(DFP) :: sigmar0, sigmai0, temp, cond, sep, vl(1, 1)
REAL(DFP) :: thetar(obj%ncv), thetai(obj%ncv), err(obj%ncv), tau(obj%ncv)
REAL(DFP) :: work(3 * obj%ncv)
REAL(DFP) :: t(obj%ncv, obj%ncv), s(obj%ncv, obj%ncv)
LOGICAL(LGT) :: isVec, isSelected(obj%ncv)

info = 0
nconv = obj%numConverged
isVec = PRESENT(z)
IF (obj%info .LT. 0 .OR. obj%task .NE. opt%done .OR. nconv .LE. 0) info = -14
IF (.NOT. ALLOCATED(obj%v)) info = -14
IF (info .NE. 0) RETURN

IF (SIZE(dr) .LT. nconv .OR. SIZE(di) .LT. nconv) info = -19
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
sigmar0 = Input(option=sigmar, default=0.0_DFP)
sigmai0 = Input(option=sigmai, default=0.0_DFP)

IF (isVec) THEN
  CALL SelectConverged(isSelected)
  IF (COUNT(isSelected) .NE. nconv) THEN
    info = -15
    RETURN
  END IF

  ! Schur form H = S T S^T
  t = obj%h
  t(3, 1) = 0.0_DFP
  s = 0.0_DFP
  DO jj = 1, ncv
    s(jj, jj) = 1.0_DFP
  END DO
  CALL F77_LAHQR(.TRUE._LGT, .TRUE._LGT, ncv, 1_I4B, ncv, t, ncv, &
                 thetar, thetai, 1_I4B, ncv, s, ncv, ierr)
  IF (ierr .NE. 0) THEN
    info = -8
    RETURN
  END IF

  ! converged values first
  IF (ANY(isSelected(nconv + 1:))) THEN
    CALL F77_TRSEN("N", "V", isSelected, ncv, t, ncv, s, ncv, &
                   thetar, thetai, numFirst, cond, sep, work, ncv, iwork, &
                   1_I4B, ierr)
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
    IF (s(jj, jj) .LT. 0.0_DFP) THEN
      t(jj, 1:nconv) = -t(jj, 1:nconv)
      t(1:nconv, jj) = -t(1:nconv, jj)
    END IF
  END DO

  ! eigenvectors of T
  isSelected = .FALSE.
  isSelected(1:nconv) = .TRUE.
  CALL F77_TREVC("R", "S", isSelected, ncv, t, ncv, vl, 1_I4B, s, ncv, ncv, &
                 numFirst, work, ierr)
  IF (ierr .NE. 0) THEN
    info = -9
    RETURN
  END IF
  CALL FinishVectors()
ELSE
  thetar(1:nconv) = obj%ritzr(1:nconv)
  thetai(1:nconv) = obj%ritzi(1:nconv)
  err(1:nconv) = obj%bounds(1:nconv)
END IF

! For a complex shift, the relation between the eigenvalues of OP and of the
! problem is not unique. The caller has to use Rayleigh quotients.
IF (obj%mode .EQ. 3 .AND. sigmai0 .EQ. 0.0_DFP) THEN
  DO jj = 1, nconv
    temp = F77_LAPY2(thetar(jj), thetai(jj))
    err(jj) = ABS(err(jj)) / temp / temp
    thetar(jj) = thetar(jj) / temp / temp + sigmar0
    thetai(jj) = -thetai(jj) / temp / temp + sigmai0
  END DO
  IF (isVec) CALL Purify()
END IF

dr(1:nconv) = thetar(1:nconv)
di(1:nconv) = thetai(1:nconv)
IF (PRESENT(bounds)) bounds(1:nconv) = ABS(err(1:nconv))
obj%numConverged = nconv

CONTAINS

! Marks the converged values among the eigenvalues of the matrix
SUBROUTINE SelectConverged(isSelected)
  LOGICAL(LGT), INTENT(OUT) :: isSelected(:)
  !! true for the converged values, in the order of the eigenvalues
  REAL(DFP) :: ritzr(ncv), ritzi(ncv), position(ncv)
  REAL(DFP) :: eps23
  INTEGER(I4B) :: ii, jj, numFound, kev, np

  eps23 = (0.5_DFP * EPSILON(1.0_DFP))**(2.0_DFP / 3.0_DFP)
  ritzr = obj%ritzr0
  ritzi = obj%ritzi0
  position = [(REAL(ii, DFP), ii=1, ncv)]
  kev = obj%nev
  np = ncv - obj%nev
  CALL GetShifts(which=obj%which, kev=kev, np=np, ritzr=ritzr, ritzi=ritzi, &
                 bounds=position)
  isSelected = .FALSE.
  numFound = 0
  DO ii = ncv, 1, -1
    IF (numFound .EQ. nconv) EXIT
    jj = NINT(position(ii))
    IF (obj%bounds0(jj) .LE. &
        obj%tol * MAX(eps23, F77_LAPY2(ritzr(ii), ritzi(ii)))) THEN
      isSelected(jj) = .TRUE.
      numFound = numFound + 1
    END IF
  END DO
END SUBROUTINE SelectConverged

! Computes the eigenvectors from the Schur vectors in z and the eigenvectors
! of T in s. Also computes the error estimates.
SUBROUTINE FinishVectors()
  INTEGER(I4B) :: ii

  ! unit length; a conjugate pair takes two columns
  ii = 1
  DO WHILE (ii .LE. nconv)
    IF (thetai(ii) .EQ. 0.0_DFP) THEN
      temp = F77_NRM2(ncv, s(:, ii), 1_I4B)
      CALL F77_SCAL(ncv, 1.0_DFP / temp, s(:, ii), 1_I4B)
      ii = ii + 1
    ELSE
      temp = F77_LAPY2(F77_NRM2(ncv, s(:, ii), 1_I4B), &
                       F77_NRM2(ncv, s(:, ii + 1), 1_I4B))
      CALL F77_SCAL(ncv, 1.0_DFP / temp, s(:, ii), 1_I4B)
      CALL F77_SCAL(ncv, 1.0_DFP / temp, s(:, ii + 1), 1_I4B)
      ii = ii + 2
    END IF
  END DO

  ! last components of the eigenvectors of H
  CALL F77_GEMV("T", ncv, nconv, 1.0_DFP, s, ncv, err, 1_I4B, 0.0_DFP, &
                work, 1_I4B)
  ii = 1
  DO WHILE (ii .LE. nconv)
    IF (thetai(ii) .EQ. 0.0_DFP) THEN
      ii = ii + 1
    ELSE
      work(ii) = F77_LAPY2(work(ii), work(ii + 1))
      work(ii + 1) = work(ii)
      ii = ii + 2
    END IF
  END DO
  err(1:nconv) = obj%rnorm * work(1:nconv)

  ! z = z s, computed in place with the QR factorization of s
  CALL F77_GEQR2(ncv, nconv, s, ncv, tau, work, ierr)
  CALL F77_ORM2R("R", "N", n, nconv, nconv, s, ncv, tau, z, n, &
                 obj%workd(:, 2), ierr)
  CALL F77_TRMM("R", "U", "N", "N", n, nconv, 1.0_DFP, s, ncv, z, n)
END SUBROUTINE FinishVectors

! One step of purification: it removes the part of the vectors in the null
! space of B. As in ARPACK, it uses the eigenvalues of the problem, and the
! content of s after the QR factorization.
SUBROUTINE Purify()
  INTEGER(I4B) :: ii

  work(1:nconv) = 0.0_DFP
  ii = 1
  DO WHILE (ii .LE. nconv)
    IF (thetai(ii) .EQ. 0.0_DFP) THEN
      IF (thetar(ii) .NE. 0.0_DFP) work(ii) = s(ncv, ii) / thetar(ii)
      ii = ii + 1
    ELSE
      temp = F77_LAPY2(thetar(ii), thetai(ii))
      work(ii) = (s(ncv, ii) * thetar(ii) + s(ncv, ii + 1) * thetai(ii)) / &
                 temp / temp
      work(ii + 1) = (s(ncv, ii + 1) * thetar(ii) - &
                      s(ncv, ii) * thetai(ii)) / temp / temp
      ii = ii + 2
    END IF
  END DO
  CALL F77_GER(n, nconv, 1.0_DFP, obj%resid, 1_I4B, work, 1_I4B, z, n)
END SUBROUTINE Purify
END PROCEDURE obj_GetEigenPairs1

END SUBMODULE EigenMethods

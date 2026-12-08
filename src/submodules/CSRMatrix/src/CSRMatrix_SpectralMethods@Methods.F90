! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(CSRMatrix_SpectralMethods) Methods
USE BaseMethod
#ifdef USE_ARPACK
USE ARPACK_SAUPD, ONLY: SAUPD_ErrorMsg
USE ARPACK_SAUPD, ONLY: SEUPD_ErrorMsg
USE EASIFEM_F77_ARPACK, ONLY: F77_SAUPD
USE EASIFEM_F77_ARPACK, ONLY: F77_SEUPD
#endif
IMPLICIT NONE

! info returned when a linear solve of the shift-invert mode fails
INTEGER(I4B), PARAMETER :: LINSOLVE_ERROR = -100
! info returned when base is built without ARPACK (easifem/base#997)
INTEGER(I4B), PARAMETER :: ARPACK_NOT_LINKED = -200
! info returned by the shift-invert mode when base is built without
! SuperLU (easifem/base#997)
INTEGER(I4B), PARAMETER :: SUPERLU_NOT_LINKED = -201

CONTAINS

!----------------------------------------------------------------------------
!                                                       SymLargestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymLargestEigenVal1
CHARACTER(*), PARAMETER :: myName = "SymLargestEigenVal1"
INTEGER(I4B), PARAMETER :: nev = 1
INTEGER(I4B) :: n, ncv0, iinfo
CHARACTER(2) :: which0
REAL(DFP) :: d(nev)

which0 = INPUT(default="LA", option=which)
n = SIZE(mat, 1)
ncv0 = INPUT(default=MIN(20_I4B, n), option=ncv)

CALL SymEigenValArpack(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
                       maxIter=INPUT(option=maxIter, default=10 * n), &
                       tol=INPUT(option=tol, default=zero), &
                       isInvert=.FALSE., routine=myName, ans=d, info=iinfo)
ans = d(1)
IF (PRESENT(info)) info = iinfo

END PROCEDURE SymLargestEigenVal1

!----------------------------------------------------------------------------
!                                                       SymLargestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymLargestEigenVal2
CHARACTER(*), PARAMETER :: myName = "SymLargestEigenVal2"
INTEGER(I4B) :: n, ncv0, iinfo
CHARACTER(2) :: which0

which0 = INPUT(default="LA", option=which)
n = SIZE(mat, 1)
ncv0 = INPUT(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=ncv)

CALL SymEigenValArpack(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
                       maxIter=INPUT(option=maxIter, default=10 * n), &
                       tol=INPUT(option=tol, default=zero), &
                       isInvert=.FALSE., routine=myName, ans=ans, &
                       info=iinfo)
IF (PRESENT(info)) info = iinfo

END PROCEDURE SymLargestEigenVal2

!----------------------------------------------------------------------------
!                                                      SymSmallestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSmallestEigenVal1
CHARACTER(*), PARAMETER :: myName = "SymSmallestEigenVal1"
INTEGER(I4B), PARAMETER :: nev = 1
INTEGER(I4B) :: n, ncv0, iinfo
CHARACTER(2) :: which0
REAL(DFP) :: d(nev)

ans = 0.0_DFP

! to get the smallest value, we find the largest value of inv(mat)
! only SA and SM are valid (easifem/base#995)
CALL GetSmallestWhich(which=which, routine=myName, which0=which0, &
                      ierr=iinfo)
IF (PRESENT(info)) info = iinfo
IF (iinfo .NE. 0) RETURN

n = SIZE(mat, 1)
ncv0 = INPUT(default=MIN(20_I4B, n), option=ncv)

CALL SymEigenValArpack(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
                       maxIter=INPUT(option=maxIter, default=10 * n), &
                       tol=INPUT(option=tol, default=zero), &
                       isInvert=.TRUE., routine=myName, ans=d, info=iinfo)
ans = d(1)
IF (PRESENT(info)) info = iinfo

END PROCEDURE SymSmallestEigenVal1

!----------------------------------------------------------------------------
!                                                      SymSmallestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSmallestEigenVal2
CHARACTER(*), PARAMETER :: myName = "SymSmallestEigenVal2"
INTEGER(I4B) :: n, ncv0, iinfo
CHARACTER(2) :: which0

ans = 0.0_DFP

! to get the smallest values, we find the largest values of inv(mat)
! only SA and SM are valid (easifem/base#995)
CALL GetSmallestWhich(which=which, routine=myName, which0=which0, &
                      ierr=iinfo)
IF (PRESENT(info)) info = iinfo
IF (iinfo .NE. 0) RETURN

n = SIZE(mat, 1)
ncv0 = INPUT(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=ncv)

CALL SymEigenValArpack(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
                       maxIter=INPUT(option=maxIter, default=10 * n), &
                       tol=INPUT(option=tol, default=zero), &
                       isInvert=.TRUE., routine=myName, ans=ans, &
                       info=iinfo)
IF (PRESENT(info)) info = iinfo

END PROCEDURE SymSmallestEigenVal2

!----------------------------------------------------------------------------
!                                                         SymEigenValArpack
!----------------------------------------------------------------------------

! Finds nev eigenvalues of the symmetric matrix mat with ARPACK
! dsaupd and dseupd. All four Sym*EigenVal routines use it, so they
! handle errors in the same way (easifem/base#996).
!
! - isInvert = .FALSE.: mode 1, ARPACK works on mat (MatVec).
! - isInvert = .TRUE.: mode 3 with sigma = 0, ARPACK works on inv(mat).
!   The first LinSolve factors the current values of mat
!   (easifem/base#703), the next ones reuse the factors.
!
! Errors are reported with ErrorMsg on stderr; the routine never stops.
! info is 0 on success, > 0 the number of values that did not converge
! in maxIter iterations (they are 0 in ans), < 0 an error (ans = 0):
! -1, -2, -3 for n, nev, ncv (CheckArpackSizes), LINSOLVE_ERROR for a
! failed linear solve, ARPACK_NOT_LINKED or SUPERLU_NOT_LINKED if base
! is built without the library (CheckLibraries), else the code of
! dsaupd or dseupd.

SUBROUTINE SymEigenValArpack(mat, nev, which0, ncv, maxIter, tol, &
                             isInvert, routine, ans, info)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  !! real symmetric sparse matrix
  INTEGER(I4B), INTENT(IN) :: nev
  !! number of eigenvalues requested
  CHARACTER(2), INTENT(IN) :: which0
  !! which of dsaupd
  INTEGER(I4B), INTENT(IN) :: ncv
  !! number of Lanczos vectors
  INTEGER(I4B), INTENT(IN) :: maxIter
  !! maximum number of iterations
  REAL(DFP), INTENT(IN) :: tol
  !! relative accuracy, 0 means machine precision
  LOGICAL(LGT), INTENT(IN) :: isInvert
  !! true for shift-invert mode with sigma = 0
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the messages
  REAL(DFP), INTENT(OUT) :: ans(nev)
  !! eigenvalues, 0 for values that did not converge
  INTEGER(I4B), INTENT(OUT) :: info
  !! status, see above

  CHARACTER(1), PARAMETER :: bmat = "I"
  INTEGER(I4B) :: ido, lworkl, ldv, iparam(11), ipntr(11), n, nconv
  REAL(DFP) :: sigma, d(nev)
  REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
  LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
  LOGICAL(LGT) :: isError, isFactored0
  TYPE(String) :: err_msg

  ans = 0.0_DFP
  n = SIZE(mat, 1)

  ! without ARPACK (or SuperLU for isInvert) info is not 0 here, so
  ! the ARPACK part below is never reached (easifem/base#997)
  CALL CheckLibraries(isInvert=isInvert, routine=routine, ierr=info)
  IF (info .NE. 0) RETURN

  CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv, routine=routine, ierr=info)
  IF (info .NE. 0) RETURN

#ifdef USE_ARPACK
  lworkl = ncv * (ncv + 8)
  ALLOCATE (resid(n), v(n, ncv), workd(3 * n), workl(lworkl), SELECT(ncv))
  ldv = SIZE(v, 1)
  ido = 0
  info = 0
  sigma = 0.0_DFP
  isError = .FALSE.
  isFactored0 = .FALSE.

  iparam = 0
  iparam(1) = 1  !! ishift
  iparam(3) = maxIter  !! maxiter
  iparam(4) = 1  !! nb
  IF (isInvert) THEN
    iparam(7) = 3  !! mode, shift-invert
  ELSE
    iparam(7) = 1  !! mode, regular
  END IF
  ipntr = 0

  saupdLoop: DO
    CALL F77_SAUPD( &
      & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
      & tol=tol, resid=resid, ncv=ncv, v=v, ldv=ldv, &
      & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl, &
      & lworkl=lworkl, info=info)

    ! info = 1: maximum number of iterations reached, iparam(5) holds
    ! the number of converged Ritz values, they are still usable
    IF (info .EQ. 1) THEN
      err_msg = SAUPD_ErrorMsg(info)
      CALL WarningMsg(msg=err_msg%chars(), file=__FILE__, &
                      routine=routine, line=__LINE__, unitno=stderr)
      EXIT saupdLoop
    END IF

    IF (info .NE. 0) THEN
      err_msg = SAUPD_ErrorMsg(info)
      CALL ErrorMsg(msg=err_msg%chars(), file=__FILE__, &
                    routine=routine, line=__LINE__, unitno=stderr)
      isError = .TRUE.
      EXIT saupdLoop
    END IF

    IF (ido .NE. -1 .AND. ido .NE. 1) EXIT saupdLoop

    ! x => workd(ipntr(1):ipntr(1)+n-1)
    ! y => workd(ipntr(2):ipntr(2)+n-1)
    CALL ApplyOperator(mat=mat, isInvert=isInvert, &
                       isFactored=isFactored0, &
                       x=workd(ipntr(1):ipntr(1) + n - 1), &
                       y=workd(ipntr(2):ipntr(2) + n - 1), &
                       routine=routine, ierr=info)
    IF (info .NE. 0) THEN
      isError = .TRUE.
      EXIT saupdLoop
    END IF
  END DO saupdLoop

  ! dsaupd failed, its state is not valid for dseupd
  IF (isError) THEN
    DEALLOCATE (resid, v, workd, workl, SELECT)
    RETURN
  END IF

  nconv = MIN(MAX(iparam(5), 0), nev)

  ! we are not getting rvec, therefore ldz=1, otherwise ldz = n
  d = 0.0_DFP
  CALL F77_SEUPD( &
    & rvec=.FALSE., howmny='All', SELECT=SELECT, &
    & d=d, z=v, ldz=1, sigma=sigma, &
    & bmat=bmat, n=n, which=which0, nev=nev, tol=tol, &
    & resid=resid, ncv=ncv, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, &
    & workl=workl, lworkl=lworkl, info=info)

  ! only the first nconv values are converged, the others stay 0
  IF (info .NE. 0) THEN
    err_msg = SEUPD_ErrorMsg(info)
    CALL ErrorMsg(msg=err_msg%chars(), file=__FILE__, &
                  routine=routine, line=__LINE__, unitno=stderr)
  ELSE
    ans(1:nconv) = d(1:nconv)
    info = nev - nconv
  END IF

  DEALLOCATE (resid, v, workd, workl, SELECT)
#endif
END SUBROUTINE SymEigenValArpack

!----------------------------------------------------------------------------
!                                                             CheckLibraries
!----------------------------------------------------------------------------

! Checks that base is built with the libraries the eigensolver needs:
! ARPACK always, SuperLU for the shift-invert mode (isInvert).
! ierr is 0 if they are there, else ARPACK_NOT_LINKED or
! SUPERLU_NOT_LINKED. An error message goes to stderr.

SUBROUTINE CheckLibraries(isInvert, routine, ierr)
  LOGICAL(LGT), INTENT(IN) :: isInvert
  !! true for shift-invert mode, which needs SuperLU
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the message
  INTEGER(I4B), INTENT(OUT) :: ierr
  !! 0, ARPACK_NOT_LINKED or SUPERLU_NOT_LINKED

  ierr = 0

#ifndef USE_ARPACK
  ierr = ARPACK_NOT_LINKED
  CALL ErrorMsg(msg="easifemBase is built without ARPACK, "// &
                "build it with USE_ARPACK", &
                file=__FILE__, routine=routine, line=__LINE__, &
                unitno=stderr)
  RETURN
#endif

#ifndef USE_SuperLU
  IF (isInvert) THEN
    ierr = SUPERLU_NOT_LINKED
    CALL ErrorMsg(msg="easifemBase is built without SuperLU, "// &
                  "build it with USE_SuperLU", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
  END IF
#endif
END SUBROUTINE CheckLibraries

!----------------------------------------------------------------------------
!                                                             ApplyOperator
!----------------------------------------------------------------------------

! Applies the operator of the ARPACK mode to x.
! isInvert = .FALSE.: y = mat * x.
! isInvert = .TRUE.: solve mat * y = x. The solve factors mat if
! isFactored is .FALSE., then isFactored becomes .TRUE.
! ierr is 0 on success and LINSOLVE_ERROR if the solve fails; the
! message goes to stderr.

SUBROUTINE ApplyOperator(mat, isInvert, isFactored, x, y, routine, ierr)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  !! real symmetric sparse matrix
  LOGICAL(LGT), INTENT(IN) :: isInvert
  !! true for shift-invert mode
  LOGICAL(LGT), INTENT(INOUT) :: isFactored
  !! true if mat holds the factors of its current values
  REAL(DFP), INTENT(IN) :: x(:)
  !! input vector
  REAL(DFP), INTENT(INOUT) :: y(:)
  !! output vector
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the message
  INTEGER(I4B), INTENT(OUT) :: ierr
  !! 0 on success, else LINSOLVE_ERROR

  INTEGER(I4B) :: info1

  ierr = 0

  IF (.NOT. isInvert) THEN
    CALL MatVec(obj=mat, x=x, y=y)
    RETURN
  END IF

  ! printStat is not passed, its default is no; yes_no_t exists only
  ! with USE_SuperLU (easifem/base#997)
  CALL LinSolve(A=mat, X=y, B=x, isTranspose=.FALSE., &
                isFactored=isFactored, info=info1)
  isFactored = .TRUE.

  IF (info1 .NE. 0) THEN
    CALL ErrorMsg(msg="LinSolve failed, errorCode = "//tostring(info1), &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    ierr = LINSOLVE_ERROR
  END IF
END SUBROUTINE ApplyOperator

!----------------------------------------------------------------------------
!                                                           CheckArpackSizes
!----------------------------------------------------------------------------

! Checks the sizes against the limits of dsaupd.
! ierr is 0 if the sizes are valid. Otherwise it is the code that
! dsaupd returns: -1 for n, -2 for nev, -3 for ncv.
! An error message goes to stderr.

SUBROUTINE CheckArpackSizes(n, nev, ncv, routine, ierr)
  INTEGER(I4B), INTENT(IN) :: n
  !! size of the eigenproblem, number of rows of mat
  INTEGER(I4B), INTENT(IN) :: nev
  !! number of eigenvalues requested
  INTEGER(I4B), INTENT(IN) :: ncv
  !! number of Lanczos vectors
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the message
  INTEGER(I4B), INTENT(OUT) :: ierr
  !! 0 if the sizes are valid, else -1, -2 or -3

  ierr = 0

  IF (n .LE. 0) THEN
    ierr = -1
    CALL ErrorMsg(msg="mat is empty, n = SIZE(mat, 1) must be positive", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    RETURN
  END IF

  IF (nev .LE. 0 .OR. nev .GE. n) THEN
    ierr = -2
    CALL ErrorMsg(msg="nev must satisfy 0 < nev < n = SIZE(mat, 1)", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    RETURN
  END IF

  IF (ncv .LE. nev .OR. ncv .GT. n) THEN
    ierr = -3
    CALL ErrorMsg(msg="NCV must satisfy nev < NCV <= n = SIZE(mat, 1)", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
  END IF
END SUBROUTINE CheckArpackSizes

!----------------------------------------------------------------------------
!                                                           GetSmallestWhich
!----------------------------------------------------------------------------

! Maps which of SymSmallestEigenVal to the which of dsaupd.
! The shift-invert mode works on inv(mat), so "SA" becomes "LA" and
! "SM" becomes "LM". The default is "SA". Case does not matter.
! Any other value gives ierr = -5 (the dsaupd code for a bad which)
! and an error message on stderr.

SUBROUTINE GetSmallestWhich(which, routine, which0, ierr)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: which
  !! which of SymSmallestEigenVal, "SA" or "SM"
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the message
  CHARACTER(2), INTENT(OUT) :: which0
  !! which for dsaupd on inv(mat), "LA" or "LM"
  INTEGER(I4B), INTENT(OUT) :: ierr
  !! 0 if which is valid, else -5

  ierr = 0
  which0 = "LA"

  IF (.NOT. PRESENT(which)) RETURN

  SELECT CASE (UpperCase(TRIM(ADJUSTL(which))))
  CASE ("SA")
    which0 = "LA"
  CASE ("SM")
    which0 = "LM"
  CASE DEFAULT
    ierr = -5
    CALL ErrorMsg(msg="which must be 'SA' or 'SM', found '"// &
                  TRIM(which)//"'", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
  END SELECT
END SUBROUTINE GetSmallestWhich

END SUBMODULE Methods

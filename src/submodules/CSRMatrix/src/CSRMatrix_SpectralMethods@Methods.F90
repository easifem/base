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
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                      SymSmallestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymLargestEigenVal1
CHARACTER(*), PARAMETER :: myName = "SymLargestEigenVal1"
INTEGER(I4B), PARAMETER :: nev = 1
INTEGER(I4B) :: ido, lworkl, ldv, info, iparam(11), ipntr(11), maxIter0, n, &
  & ncv0
CHARACTER(1), PARAMETER :: bmat = "I"
CHARACTER(2) :: which0
REAL(DFP) :: tol0, d(nev), sigma
REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
TYPE(String) :: err_msg
LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
!
! int scalar
!
which0 = INPUT(default="LA", option=which)
n = SIZE(mat, 1)
ncv0 = input(default=MIN(20_I4B, n), option=ncv)

CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv0, routine=myName, ierr=info)
IF (info .NE. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF

lworkl = ncv0 * (ncv0 + 8)
ALLOCATE (resid(n), v(n, ncv0), workd(3 * n), workl(lworkl), SELECT(ncv0))
ldv = SIZE(v, 1)
ido = 0
info = 0
maxIter0 = INPUT(option=maxIter, default=10 * n)
tol0 = INPUT(option=tol, default=zero)
!
! iparam
!
iparam(1) = 1 !! ishift
iparam(3) = maxIter0 !! maxiter
iparam(4) = 1 !! nb
iparam(7) = 1 !! mode
iparam(2) = 0 !! deprecated
iparam(5) = 0 !! out
iparam(6) = 0 !! iupd, deprecated
iparam(8) = 0 !! np, na
iparam(9:11) = 0 !! OUT
ipntr = 0
!
DO
  CALL F77_SAUPD( &
    & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
    & tol=tol0, resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl,  &
    & lworkl=lworkl, info=info)
  !
  IF (info .NE. 0) THEN
    err_msg = SAUPD_ErrorMsg(info)
    CALL Display(err_msg, msg="", unitno=stdout)
    ans = 0.0_DFP
    EXIT
  END IF
  !
  IF (ido .EQ. -1 .OR. ido .EQ. 1) THEN
    !
    ! Perform MatVec Mult
    ! y = MATMUL(mat, X)
    ! x => WORKD(ipntr(1):ipntr(1)+N-1)
    ! y => WORKD(ipntr(2):ipntr(2)+N-1)
    !
    CALL MatVec( &
     & obj=mat, &
     & x=workd(ipntr(1):ipntr(1) + n - 1), &
     & y=workd(ipntr(2):ipntr(2) + n - 1))
    !
  ELSE
    EXIT
  END IF
END DO
!
! we are not getting rvec, therefore ldz=1,
! othereise ldz = N
!
CALL F77_SEUPD( &
  & rvec=.FALSE., howmny='All', SELECT=SELECT, &
  & d=d, z=v, ldz=1, sigma=sigma, &
  & bmat=bmat, n=n, which=which0, nev=nev, tol=tol0, &
  & resid=resid, ncv=ncv0, v=v, ldv=ldv, &
  & iparam=iparam, ipntr=ipntr, workd=workd, &
  & workl=workl, lworkl=lworkl, info=info)
!
IF (info .NE. 0) THEN
  err_msg = SEUPD_ErrorMsg(INFO)
  CALL Display(err_msg, msg="", unitno=stdout)
  ans = 0.0_DFP
ELSE
  ans = d(1)
END IF
!
DEALLOCATE (resid, v, workd, workl, SELECT)
!
END PROCEDURE SymLargestEigenVal1

!----------------------------------------------------------------------------
!                                                     SymLargestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymLargestEigenVal2
CHARACTER(*), PARAMETER :: myName = "SymLargestEigenVal2"
INTEGER(I4B) :: ido, lworkl, ldv, info, iparam(11), ipntr(11), maxIter0, n, &
  & ncv0
CHARACTER(1), PARAMETER :: bmat = "I"
CHARACTER(2) :: which0
REAL(DFP) :: tol0, sigma
REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
TYPE(String) :: err_msg
LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
!
! int scalar
!
which0 = INPUT(default="LA", option=which)
n = SIZE(mat, 1)
ncv0 = input(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=ncv)

CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv0, routine=myName, ierr=info)
IF (info .NE. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF

lworkl = ncv0 * (ncv0 + 8)
ALLOCATE (resid(n), v(n, ncv0), workd(3 * n), workl(lworkl), SELECT(ncv0))
ldv = SIZE(v, 1)
ido = 0
info = 0
maxIter0 = INPUT(option=maxIter, default=10 * n)
tol0 = INPUT(option=tol, default=zero)
!
! iparam
!
iparam(1) = 1 !! ishift
iparam(3) = maxIter0 !! maxiter
iparam(4) = 1 !! nb
iparam(7) = 1 !! mode
iparam(2) = 0 !! deprecated
iparam(5) = 0 !! out
iparam(6) = 0 !! iupd, deprecated
iparam(8) = 0 !! np, na
iparam(9:11) = 0 !! OUT
ipntr = 0
!
DO
  CALL F77_SAUPD( &
    & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
    & tol=tol0, resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl,  &
    & lworkl=lworkl, info=info)
  !
  IF (info .NE. 0) THEN
    err_msg = SAUPD_ErrorMsg(info)
    CALL Display(err_msg, msg="", unitno=stdout)
    ans = 0.0_DFP
    EXIT
  END IF
  !
  IF (ido .EQ. -1 .OR. ido .EQ. 1) THEN
    !
    ! Perform MatVec Mult
    ! y = MATMUL(mat, X)
    ! x => WORKD(ipntr(1):ipntr(1)+N-1)
    ! y => WORKD(ipntr(2):ipntr(2)+N-1)
    !
    CALL MatVec( &
     & obj=mat, &
     & x=workd(ipntr(1):ipntr(1) + n - 1), &
     & y=workd(ipntr(2):ipntr(2) + n - 1))
    !
  ELSE
    EXIT
  END IF
END DO
!
! we are not getting rvec, therefore ldz=1,
! othereise ldz = N
!
CALL F77_SEUPD( &
  & rvec=.FALSE., howmny='All', SELECT=SELECT, &
  & d=ans, z=v, ldz=1, sigma=sigma, &
  & bmat=bmat, n=n, which=which0, nev=nev, tol=tol0, &
  & resid=resid, ncv=ncv0, v=v, ldv=ldv, &
  & iparam=iparam, ipntr=ipntr, workd=workd, &
  & workl=workl, lworkl=lworkl, info=info)
!!
IF (info .NE. 0) THEN
  err_msg = SEUPD_ErrorMsg(INFO)
  CALL Display(err_msg, msg="", unitno=stdout)
  ans = 0.0_DFP
END IF
!
DEALLOCATE (resid, v, workd, workl, SELECT)
!
END PROCEDURE SymLargestEigenVal2

!----------------------------------------------------------------------------
!                                                      SymSmallestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSmallestEigenVal1
CHARACTER(*), PARAMETER :: myName = "SymSmallestEigenVal1"
INTEGER(I4B), PARAMETER :: nev = 1
INTEGER(I4B) :: ido, lworkl, ldv, info, iparam(11), ipntr(11), maxIter0, n, &
  & ncv0, ii
CHARACTER(1), PARAMETER :: bmat = "I", uplo = "U"
CHARACTER(2) :: which0
REAL(DFP) :: tol0, d(nev), sigma0
REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
TYPE(String) :: err_msg
LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
INTEGER(I4B) :: info1
LOGICAL(LGT) :: isFactored0
!
! int scalar
!
sigma0 = 0.0_DFP
! the first LinSolve factors the current values of mat (easifem/base#703)
isFactored0 = .FALSE.
!
! note to get smallest value, we transform the problem to
! find largest value.
! only SA and SM are valid (easifem/base#995)
!
CALL GetSmallestWhich(which=which, routine=myName, which0=which0, &
                      ierr=info)
IF (info .NE. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF
!
n = SIZE(mat, 1)
ncv0 = input(default=MIN(20_I4B, n), option=ncv)

CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv0, routine=myName, ierr=info)
IF (info .NE. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF

lworkl = ncv0 * (ncv0 + 8)
ALLOCATE (resid(n), v(n, ncv0), workd(3 * n), workl(lworkl), SELECT(ncv0))
ldv = SIZE(v, 1)
ido = 0
info = 0
maxIter0 = INPUT(option=maxIter, default=10 * n)
tol0 = INPUT(option=tol, default=zero)
!
! iparam
!
iparam(1) = 1 !! ishift
iparam(3) = maxIter0 !! maxiter
iparam(4) = 1 !! nb
iparam(7) = 3 !! mode
iparam(2) = 0 !! deprecated
iparam(5) = 0 !! out
iparam(6) = 0 !! iupd, deprecated
iparam(8) = 0 !! np, na
iparam(9:11) = 0 !! OUT
ipntr = 0
!
DO
  !
  CALL F77_SAUPD( &
    & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
    & tol=tol0, resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl,  &
    & lworkl=lworkl, info=info)
  !
  IF (info .NE. 0) THEN
    err_msg = SAUPD_ErrorMsg(info)
    CALL Display(err_msg, msg="", unitno=stdout)
    ans = 0.0_DFP
    EXIT
  END IF
  !
  IF (ido .EQ. -1 .OR. ido .EQ. 1) THEN
    !
    ! LU Solve
    ! mat0 * y = x
    ! x => WORKD(ipntr(1):ipntr(1)+N-1)
    ! y => WORKD(ipntr(2):ipntr(2)+N-1)
    !
    CALL LinSolve( &
      & A=mat, &
      & X=WORKD(ipntr(2):ipntr(2) + N - 1), &
      & B=WORKD(ipntr(1):ipntr(1) + N - 1), &
      & isTranspose=.FALSE., &
      & isFactored=isFactored0, &
      & PrintStat=yes_no_t%NO, &
      & info=info1)
    isFactored0 = .TRUE.
    !
    IF (info1 .NE. 0) THEN
      CALL ErrorMsg( &
        & msg="Error occured in LinSolve() errorCode="//tostring(info1), &
        & file=__FILE__, &
        & line=__LINE__, &
        & routine="SymSmallestEigenVal1()")
      STOP
    END IF
    !!
  ELSE
    EXIT
  END IF
END DO
!
! we are not getting rvec, therefore ldz=1,
! othereise ldz = N
!
IF (info .EQ. 0) THEN
  CALL F77_SEUPD( &
    & rvec=.FALSE., howmny='All', SELECT=SELECT, &
    & d=d, z=v, ldz=1, sigma=sigma0, &
    & bmat=bmat, n=n, which=which0, nev=nev, tol=tol0, &
    & resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, &
    & workl=workl, lworkl=lworkl, info=info)
  !
  IF (info .NE. 0) THEN
    err_msg = SEUPD_ErrorMsg(info)
    CALL Display(err_msg, msg="", unitno=stdout)
    STOP
  ELSE
    ans = d(1)
  END IF
END IF
!
DEALLOCATE (resid, v, workd, workl, SELECT)
!
END PROCEDURE SymSmallestEigenVal1

!----------------------------------------------------------------------------
!                                                      SymSmallestEigenVal
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSmallestEigenVal2
CHARACTER(*), PARAMETER :: myName = "SymSmallestEigenVal2"
INTEGER(I4B) :: ido, lworkl, ldv, info, iparam(11), &
  & ipntr(11), maxIter0, n, ncv0, ii
CHARACTER(1), PARAMETER :: bmat = "I"
CHARACTER(2) :: which0
REAL(DFP) :: tol0, sigma0
REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
TYPE(String) :: err_msg
LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
INTEGER(I4B) :: info1
LOGICAL(LGT) :: isFactored0
!
! int scalar
!
sigma0 = 0.0_DFP
! sigma0 = INPUT(default=0.0_DFP, option=sigma)
! the first LinSolve factors the current values of mat (easifem/base#703)
isFactored0 = .FALSE.
!
! note to get smallest value, we transform the problem to
! find largest value.
! only SA and SM are valid (easifem/base#995)
!
CALL GetSmallestWhich(which=which, routine=myName, which0=which0, &
                      ierr=info)
IF (info .NE. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF
!
n = SIZE(mat, 1)
ncv0 = input(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=ncv)

CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv0, routine=myName, ierr=info)
IF (info .NE. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF

lworkl = ncv0 * (ncv0 + 8)
ALLOCATE (resid(n), v(n, ncv0), workd(3 * n), workl(lworkl), SELECT(ncv0))
ldv = SIZE(v, 1)
ido = 0
info = 0
maxIter0 = INPUT(option=maxIter, default=10 * n)
tol0 = INPUT(option=tol, default=zero)
!
! iparam
!
iparam(1) = 1 !! ishift
iparam(3) = maxIter0 !! maxiter
iparam(4) = 1 !! nb
iparam(7) = 3 !! mode
iparam(2) = 0 !! deprecated
iparam(5) = 0 !! out
iparam(6) = 0 !! iupd, deprecated
iparam(8) = 0 !! np, na
iparam(9:11) = 0 !! OUT
ipntr = 0
!
DO
  !
  CALL F77_SAUPD( &
    & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
    & tol=tol0, resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl,  &
    & lworkl=lworkl, info=info)
  !
  IF (info .NE. 0) THEN
    err_msg = SAUPD_ErrorMsg(info)
    CALL Display(err_msg, msg="", unitno=stdout)
    ans = 0.0_DFP
    STOP
  END IF
  !
  IF (ido .EQ. -1 .OR. ido .EQ. 1) THEN
    !
    ! LU Solve
    ! mat0 * y = x
    ! x => WORKD(ipntr(1):ipntr(1)+N-1)
    ! y => WORKD(ipntr(2):ipntr(2)+N-1)
    !
    CALL LinSolve( &
      & A=mat, &
      & X=WORKD(ipntr(2):ipntr(2) + N - 1), &
      & B=WORKD(ipntr(1):ipntr(1) + N - 1), &
      & isTranspose=.FALSE., &
      & isFactored=isFactored0, &
      & PrintStat=yes_no_t%NO, &
      & info=info1)
    isFactored0 = .TRUE.
    !
    IF (info1 .NE. 0) THEN
      CALL ErrorMsg( &
        & msg="Error occured in LinSolve() errorCode="//tostring(info1), &
        & file=__FILE__, &
        & line=__LINE__, &
        & routine="SymSmallestEigenVal2()")
      STOP
    END IF
    !!
  ELSE
    EXIT
  END IF
END DO
!
! we are not getting rvec, therefore ldz=1,
! othereise ldz = N
!
IF (info .EQ. 0) THEN
  CALL F77_SEUPD( &
    & rvec=.FALSE., howmny='All', SELECT=SELECT, &
    & d=ans, z=v, ldz=1, sigma=sigma0, &
    & bmat=bmat, n=n, which=which0, nev=nev, tol=tol0, &
    & resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, &
    & workl=workl, lworkl=lworkl, info=info)
  !
  IF (info .NE. 0) THEN
    err_msg = SEUPD_ErrorMsg(info)
    CALL Display(err_msg, msg="", unitno=stdout)
    ans = 0.0
  END IF
END IF
!
! Cleanup
!
DEALLOCATE (resid, v, workd, workl, SELECT)
!
END PROCEDURE SymSmallestEigenVal2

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

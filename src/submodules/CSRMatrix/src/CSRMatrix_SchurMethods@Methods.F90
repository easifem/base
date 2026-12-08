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

!> author: Vikas Sharma, Ph. D.
! date: 14 July 2021
! summary: This submodule contains the methods for sparse matrix

SUBMODULE(CSRMatrix_SchurMethods) Methods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                   AMatvec
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_AMatvec
REAL(DFP), ALLOCATABLE :: dummyVec(:)
INTEGER(I4B) :: m, n

n = SIZE(B, 1)
m = SIZE(B, 2)

IF (n .NE. SIZE(A, 1) &
  & .OR. SIZE(A, 2) .NE. n &
  & .OR. SIZE(x) .NE. m &
  & .OR. SIZE(y) .NE. m) THEN
  CALL Errormsg( &
    & msg="Shape of A and B are not compatible", &
    & file=__FILE__, &
    & routine="csrMat_AMatvec()", &
    & line=__LINE__, &
    & unitno=stderr)
  STOP
END IF

ALLOCATE (dummyVec(n))

CALL MatVec(obj=B, x=x, y=dummyVec, isTranspose=.FALSE.)
CALL LinSolve(A=A, B=dummyVec, isTranspose=.FALSE., isFactored=.TRUE.)
CALL MatVec(obj=B, x=dummyVec, y=y, isTranspose=.TRUE.)

DEALLOCATE (dummyVec)

END PROCEDURE csrMat_AMatvec

!----------------------------------------------------------------------------
!                                                                   AtMatvec
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_AtMatVec
REAL(DFP), ALLOCATABLE :: dummyVec(:)
INTEGER(I4B) :: m, n
LOGICAL(LGT) :: isASym0

n = SIZE(B, 1)
m = SIZE(B, 2)

IF (n .NE. SIZE(A, 1) &
  & .OR. SIZE(A, 2) .NE. n &
  & .OR. SIZE(x) .NE. m &
  & .OR. SIZE(y) .NE. m) THEN
  CALL Errormsg( &
    & msg="Shape of A and B are not compatible", &
    & file=__FILE__, &
    & routine="csrMat_AtMatvec()", &
    & line=__LINE__, &
    & unitno=stderr)
  STOP
END IF

isASym0 = Input(option=isASym, default=.FALSE.)

ALLOCATE (dummyVec(n))

CALL MatVec(obj=B, x=x, y=dummyVec, isTranspose=.FALSE.)

CALL LinSolve( &
  & A=A, &
  & B=dummyVec, &
  & isTranspose=(.NOT. isASym0), &
  & isFactored=.TRUE.)

CALL MatVec( &
  & obj=B, &
  & x=dummyVec, &
  & y=y, &
  & isTranspose=.TRUE.)

DEALLOCATE (dummyVec)

END PROCEDURE csrMat_AtMatVec

!----------------------------------------------------------------------------
!                                                                     MatVec
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_SchurMatVec
LOGICAL(LGT) :: trans
trans = INPUT(option=isTranspose, default=.FALSE.)
IF (trans) THEN
  CALL csrMat_AtMatvec(A=A, B=B, x=x, y=y, isASym=isASym)
ELSE
  CALL csrMat_AMatvec(A=A, B=B, x=x, y=y)
END IF
END PROCEDURE csrMat_SchurMatVec

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSchurLargestEigenVal1
CHARACTER(*), PARAMETER :: myName = "SymSchurLargestEigenVal1"
INTEGER(I4B), PARAMETER :: nev = 1
INTEGER(I4B) :: ido, lworkl, ldv, iinfo, iparam(11), ipntr(11), maxIter0, &
  & n, ncv0, nconv
CHARACTER(1), PARAMETER :: bmat = "I"
CHARACTER(2) :: which0
REAL(DFP) :: tol0, d(nev), sigma
REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
TYPE(String) :: err_msg
LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
LOGICAL(LGT) :: isSaupdError
!
! int scalar
!
ans = 0.0_DFP
which0 = INPUT(default="LA", option=which)
n = SIZE(B, 2)
ncv0 = input(default=MIN(20_I4B, n), option=ncv)

CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv0, routine=myName, &
                      ierr=iinfo)
IF (PRESENT(info)) info = iinfo
IF (iinfo .NE. 0) RETURN

lworkl = ncv0 * (ncv0 + 8)
ALLOCATE (resid(n), v(n, ncv0), workd(3 * n), workl(lworkl), SELECT(ncv0))
ldv = SIZE(v, 1)
ido = 0
iinfo = 0
isSaupdError = .FALSE.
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
saupdLoop: DO
  CALL F77_SAUPD( &
    & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
    & tol=tol0, resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl,  &
    & lworkl=lworkl, info=iinfo)
  !
  ! iinfo = 1: maximum number of iterations reached, iparam(5) holds
  ! the number of converged Ritz values, they are still usable
  IF (iinfo .EQ. 1) THEN
    err_msg = SAUPD_ErrorMsg(iinfo)
    CALL Display(err_msg, msg="WARNING: ", unitno=stderr)
    EXIT saupdLoop
  END IF
  !
  IF (iinfo .NE. 0) THEN
    err_msg = SAUPD_ErrorMsg(iinfo)
    CALL Display(err_msg, msg="", unitno=stderr)
    isSaupdError = .TRUE.
    EXIT saupdLoop
  END IF
  !
  IF (ido .EQ. -1 .OR. ido .EQ. 1) THEN
    !
    ! Perform MatVec Mult
    ! y = MATMUL(mat, X)
    ! x => WORKD(ipntr(1):ipntr(1)+N-1)
    ! y => WORKD(ipntr(2):ipntr(2)+N-1)
    !
    CALL SchurMatVec( &
      & A=A, &
      & B=B, &
      & x=workd(ipntr(1):ipntr(1) + n - 1), &
      & y=workd(ipntr(2):ipntr(2) + n - 1), &
      & isTranspose=.FALSE., &
      & isASym=.TRUE.)
    !
  ELSE
    EXIT saupdLoop
  END IF
END DO saupdLoop

! dsaupd failed, its state is not valid for dseupd
IF (isSaupdError) THEN
  IF (PRESENT(info)) info = iinfo
  DEALLOCATE (resid, v, workd, workl, SELECT)
  RETURN
END IF

nconv = MIN(MAX(iparam(5), 0), nev)

! we are not getting rvec, therefore ldz=1,
! othereise ldz = N
CALL F77_SEUPD( &
  & rvec=.FALSE., howmny='All', SELECT=SELECT, &
  & d=d, z=v, ldz=1, sigma=sigma, &
  & bmat=bmat, n=n, which=which0, nev=nev, tol=tol0, &
  & resid=resid, ncv=ncv0, v=v, ldv=ldv, &
  & iparam=iparam, ipntr=ipntr, workd=workd, &
  & workl=workl, lworkl=lworkl, info=iinfo)

IF (iinfo .NE. 0) THEN
  err_msg = SEUPD_ErrorMsg(iinfo)
  CALL Display(err_msg, msg="", unitno=stderr)
  IF (PRESENT(info)) info = iinfo
ELSE
  IF (nconv .GE. nev) ans = d(1)
  IF (PRESENT(info)) info = nev - nconv
END IF

DEALLOCATE (resid, v, workd, workl, SELECT)

END PROCEDURE SymSchurLargestEigenVal1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSchurLargestEigenVal2
CHARACTER(*), PARAMETER :: myName = "SymSchurLargestEigenVal2"
INTEGER(I4B) :: ido, lworkl, ldv, iinfo, iparam(11), ipntr(11), maxIter0, &
  & n, ncv0, nconv
CHARACTER(1), PARAMETER :: bmat = "I"
CHARACTER(2) :: which0
REAL(DFP) :: tol0, sigma, d(nev)
REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:)
TYPE(String) :: err_msg
LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
LOGICAL(LGT) :: isSaupdError
!
! int scalar
!
ans = 0.0_DFP
which0 = INPUT(default="LA", option=which)
n = SIZE(B, 2)

ncv0 = input(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=ncv)

CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv0, routine=myName, &
                      ierr=iinfo)
IF (PRESENT(info)) info = iinfo
IF (iinfo .NE. 0) RETURN

lworkl = ncv0 * (ncv0 + 8)
ALLOCATE (resid(n), v(n, ncv0), workd(3 * n), workl(lworkl), SELECT(ncv0))
ldv = SIZE(v, 1)
ido = 0
iinfo = 0
isSaupdError = .FALSE.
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
saupdLoop: DO
  CALL F77_SAUPD( &
    & ido=ido, bmat=bmat, n=n, which=which0, nev=nev, &
    & tol=tol0, resid=resid, ncv=ncv0, v=v, ldv=ldv, &
    & iparam=iparam, ipntr=ipntr, workd=workd, workl=workl,  &
    & lworkl=lworkl, info=iinfo)
  !
  ! iinfo = 1: maximum number of iterations reached, iparam(5) holds
  ! the number of converged Ritz values, they are still usable
  IF (iinfo .EQ. 1) THEN
    err_msg = SAUPD_ErrorMsg(iinfo)
    CALL Display(err_msg, msg="WARNING: ", unitno=stderr)
    EXIT saupdLoop
  END IF
  !
  IF (iinfo .NE. 0) THEN
    err_msg = SAUPD_ErrorMsg(iinfo)
    CALL Display(err_msg, msg="", unitno=stderr)
    isSaupdError = .TRUE.
    EXIT saupdLoop
  END IF
  !
  IF (ido .EQ. -1 .OR. ido .EQ. 1) THEN
    !
    ! Perform MatVec Mult
    ! y = MATMUL(mat, X)
    ! x => WORKD(ipntr(1):ipntr(1)+N-1)
    ! y => WORKD(ipntr(2):ipntr(2)+N-1)
    !
    CALL SchurMatVec( &
      & A=A, &
      & B=B, &
      & x=workd(ipntr(1):ipntr(1) + n - 1), &
      & y=workd(ipntr(2):ipntr(2) + n - 1), &
      & isTranspose=.FALSE., &
      & isASym=.TRUE.)
    !
  ELSE
    EXIT saupdLoop
  END IF
END DO saupdLoop

! dsaupd failed, its state is not valid for dseupd
IF (isSaupdError) THEN
  IF (PRESENT(info)) info = iinfo
  DEALLOCATE (resid, v, workd, workl, SELECT)
  RETURN
END IF

nconv = MIN(MAX(iparam(5), 0), nev)

! we are not getting rvec, therefore ldz=1,
! othereise ldz = N
d = 0.0_DFP
CALL F77_SEUPD( &
  & rvec=.FALSE., howmny='All', SELECT=SELECT, &
  & d=d, z=v, ldz=1, sigma=sigma, &
  & bmat=bmat, n=n, which=which0, nev=nev, tol=tol0, &
  & resid=resid, ncv=ncv0, v=v, ldv=ldv, &
  & iparam=iparam, ipntr=ipntr, workd=workd, &
  & workl=workl, lworkl=lworkl, info=iinfo)

! only the first nconv values are converged, the others stay 0
IF (iinfo .NE. 0) THEN
  err_msg = SEUPD_ErrorMsg(iinfo)
  CALL Display(err_msg, msg="", unitno=stderr)
  IF (PRESENT(info)) info = iinfo
ELSE
  ans(1:nconv) = d(1:nconv)
  IF (PRESENT(info)) info = nev - nconv
END IF

DEALLOCATE (resid, v, workd, workl, SELECT)

END PROCEDURE SymSchurLargestEigenVal2

!----------------------------------------------------------------------------
!                                                           CheckArpackSizes
!----------------------------------------------------------------------------

! Checks the sizes against the limits of dsaupd.
! ierr is 0 if the sizes are valid. Otherwise it is the code that
! dsaupd returns: -1 for n, -2 for nev, -3 for ncv.
! An error message goes to stderr.

SUBROUTINE CheckArpackSizes(n, nev, ncv, routine, ierr)
  INTEGER(I4B), INTENT(IN) :: n
  !! size of the eigenproblem, number of columns of B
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
    CALL ErrorMsg(msg="B has no columns, n = SIZE(B, 2) must be "// &
                  "positive", file=__FILE__, routine=routine, &
                  line=__LINE__, unitno=stderr)
    RETURN
  END IF

  IF (nev .LE. 0 .OR. nev .GE. n) THEN
    ierr = -2
    CALL ErrorMsg(msg="nev must satisfy 0 < nev < n = SIZE(B, 2)", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    RETURN
  END IF

  IF (ncv .LE. nev .OR. ncv .GT. n) THEN
    ierr = -3
    CALL ErrorMsg(msg="NCV must satisfy nev < NCV <= n = SIZE(B, 2)", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
  END IF
END SUBROUTINE CheckArpackSizes

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

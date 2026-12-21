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
! info returned when mat, massMat and eigenVec do not fit together
INTEGER(I4B), PARAMETER :: SHAPE_ERROR = -300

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
!                                                             SymLargestEigen
!----------------------------------------------------------------------------

MODULE PROCEDURE SymLargestEigen1
CHARACTER(*), PARAMETER :: myName = "SymLargestEigen1"
INTEGER(I4B) :: iinfo
CHARACTER(2) :: which0

which0 = INPUT(default="LA", option=which)

CALL SymEigenPairs(mat=mat, eigenVal=eigenVal, which0=which0, &
                   isInvert=.FALSE., routine=myName, info=iinfo, &
                   eigenVec=eigenVec, &
                   NCV=NCV, maxIter=maxIter, tol=tol)
IF (PRESENT(info)) info = iinfo
END PROCEDURE SymLargestEigen1

!----------------------------------------------------------------------------
!                                                             SymLargestEigen
!----------------------------------------------------------------------------

MODULE PROCEDURE SymLargestEigen2
CHARACTER(*), PARAMETER :: myName = "SymLargestEigen2"
INTEGER(I4B) :: iinfo
CHARACTER(2) :: which0

which0 = INPUT(default="LA", option=which)

CALL SymEigenPairs(mat=mat, eigenVal=eigenVal, which0=which0, &
                   isInvert=.FALSE., routine=myName, info=iinfo, &
                   massMat=massMat, eigenVec=eigenVec, &
                   NCV=NCV, maxIter=maxIter, tol=tol)
IF (PRESENT(info)) info = iinfo
END PROCEDURE SymLargestEigen2

!----------------------------------------------------------------------------
!                                                            SymSmallestEigen
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSmallestEigen1
CHARACTER(*), PARAMETER :: myName = "SymSmallestEigen1"
INTEGER(I4B) :: iinfo
CHARACTER(2) :: which0

CALL GetSmallestWhich(which=which, routine=myName, which0=which0, &
                      ierr=iinfo)
IF (iinfo .NE. 0) THEN
  eigenVal = 0.0_DFP
  IF (PRESENT(eigenVec)) eigenVec = 0.0_DFP
  IF (PRESENT(info)) info = iinfo
  RETURN
END IF

CALL SymEigenPairs(mat=mat, eigenVal=eigenVal, which0=which0, &
                   isInvert=.TRUE., routine=myName, info=iinfo, &
                   eigenVec=eigenVec, sigma=sigma, &
                   NCV=NCV, maxIter=maxIter, tol=tol)
IF (PRESENT(info)) info = iinfo
END PROCEDURE SymSmallestEigen1

!----------------------------------------------------------------------------
!                                                            SymSmallestEigen
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSmallestEigen2
CHARACTER(*), PARAMETER :: myName = "SymSmallestEigen2"
INTEGER(I4B) :: iinfo
CHARACTER(2) :: which0

CALL GetSmallestWhich(which=which, routine=myName, which0=which0, &
                      ierr=iinfo)
IF (iinfo .NE. 0) THEN
  eigenVal = 0.0_DFP
  IF (PRESENT(eigenVec)) eigenVec = 0.0_DFP
  IF (PRESENT(info)) info = iinfo
  RETURN
END IF

CALL SymEigenPairs(mat=mat, eigenVal=eigenVal, which0=which0, &
                   isInvert=.TRUE., routine=myName, info=iinfo, &
                   massMat=massMat, eigenVec=eigenVec, sigma=sigma, &
                   NCV=NCV, maxIter=maxIter, tol=tol)
IF (PRESENT(info)) info = iinfo
END PROCEDURE SymSmallestEigen2

!----------------------------------------------------------------------------
!                                                               SymEigenPairs
!----------------------------------------------------------------------------

! Common part of SymLargestEigen and SymSmallestEigen. It checks the
! shapes, sets the defaults and calls SymEigenValArpack. Then it sorts
! the converged eigenvalues in increasing order. The meaning of info is
! that of SymEigenValArpack, or SHAPE_ERROR.

SUBROUTINE SymEigenPairs(mat, eigenVal, which0, isInvert, routine, info, &
                         massMat, eigenVec, sigma, NCV, maxIter, tol)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  !! real symmetric sparse matrix
  REAL(DFP), INTENT(OUT) :: eigenVal(:)
  !! eigenvalues, its size is the number of eigenvalues requested
  CHARACTER(2), INTENT(IN) :: which0
  !! which of dsaupd
  LOGICAL(LGT), INTENT(IN) :: isInvert
  !! true for shift-invert mode
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the messages
  INTEGER(I4B), INTENT(OUT) :: info
  !! status
  TYPE(CSRMatrix_), OPTIONAL, INTENT(INOUT) :: massMat
  !! second matrix of the generalized problem
  REAL(DFP), OPTIONAL, INTENT(OUT) :: eigenVec(:, :)
  !! eigenvectors, one per column
  REAL(DFP), OPTIONAL, INTENT(IN) :: sigma
  !! shift, default 0
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
  !! number of Lanczos vectors
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
  !! maximum number of iterations
  REAL(DFP), OPTIONAL, INTENT(IN) :: tol
  !! relative accuracy

  INTEGER(I4B) :: n, nev, ii, jj
  REAL(DFP) :: temp
  LOGICAL(LGT) :: isok

  eigenVal = 0.0_DFP
  IF (PRESENT(eigenVec)) eigenVec = 0.0_DFP

  n = SIZE(mat, 1)
  nev = SIZE(eigenVal)

  isok = SIZE(mat, 2) .EQ. n
  IF (PRESENT(massMat)) THEN
    isok = isok .AND. SIZE(massMat, 1) .EQ. n .AND. SIZE(massMat, 2) .EQ. n
  END IF
  IF (PRESENT(eigenVec)) THEN
    isok = isok .AND. SIZE(eigenVec, 1) .EQ. n &
           .AND. SIZE(eigenVec, 2) .EQ. nev
  END IF

  IF (.NOT. isok) THEN
    info = SHAPE_ERROR
    CALL ErrorMsg(msg="mat and massMat must be n by n, and eigenVec "// &
                  "must be n by SIZE(eigenVal)", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    RETURN
  END IF

  CALL SymEigenValArpack( &
    mat=mat, nev=nev, which0=which0, &
    ncv=INPUT(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=NCV), &
    maxIter=INPUT(option=maxIter, default=10 * n), &
    tol=INPUT(option=tol, default=zero), isInvert=isInvert, &
    routine=routine, ans=eigenVal, info=info, massMat=massMat, &
    eigenVec=eigenVec, sigma=sigma)

  IF (info .LT. 0) RETURN

  ! selection sort of the nev - info converged values
  sortLoop: DO ii = 1, nev - info - 1
    jj = ii - 1 + MINLOC(eigenVal(ii:nev - info), dim=1)
    IF (jj .EQ. ii) CYCLE sortLoop
    temp = eigenVal(ii)
    eigenVal(ii) = eigenVal(jj)
    eigenVal(jj) = temp
    IF (PRESENT(eigenVec)) CALL SwapColumns(eigenVec(:, ii), eigenVec(:, jj))
  END DO sortLoop
END SUBROUTINE SymEigenPairs

!----------------------------------------------------------------------------
!                                                                 SwapColumns
!----------------------------------------------------------------------------

PURE SUBROUTINE SwapColumns(a, b)
  REAL(DFP), INTENT(INOUT) :: a(:), b(:)
  !! vectors of the same size
  REAL(DFP) :: temp
  INTEGER(I4B) :: ii

  DO ii = 1, SIZE(a)
    temp = a(ii)
    a(ii) = b(ii)
    b(ii) = temp
  END DO
END SUBROUTINE SwapColumns

!----------------------------------------------------------------------------
!                                                         SymEigenValArpack
!----------------------------------------------------------------------------

! Finds nev eigenvalues, and optionally the eigenvectors, with ARPACK
! dsaupd and dseupd. The problem is mat x = lambda x, or
! mat x = lambda massMat x if massMat is present. All Sym*EigenVal and
! Sym*Eigen routines use it, so they handle errors in the same way
! (easifem/base#996).
!
! - isInvert = .FALSE., no massMat: mode 1, ARPACK works on mat (MatVec).
! - isInvert = .FALSE., massMat: mode 2, ARPACK works on
!   inv(massMat) mat.
! - isInvert = .TRUE.: mode 3, ARPACK works on inv(mat - sigma massMat),
!   where massMat is the identity if it is absent.
!
! In modes 2 and 3 the first LinSolve factors the current values of the
! matrix (easifem/base#703), the next ones reuse the factors.
!
! Errors are reported with ErrorMsg on stderr; the routine never stops.
! info is 0 on success, > 0 the number of values that did not converge
! in maxIter iterations (they are 0 in ans), < 0 an error (ans = 0):
! -1, -2, -3 for n, nev, ncv (CheckArpackSizes), LINSOLVE_ERROR for a
! failed linear solve, ARPACK_NOT_LINKED or SUPERLU_NOT_LINKED if base
! is built without the library (CheckLibraries), else the code of
! dsaupd or dseupd.

SUBROUTINE SymEigenValArpack(mat, nev, which0, ncv, maxIter, tol, &
                             isInvert, routine, ans, info, massMat, &
                             eigenVec, sigma)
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
  !! true for shift-invert mode
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the messages
  REAL(DFP), INTENT(OUT) :: ans(nev)
  !! eigenvalues, 0 for values that did not converge
  INTEGER(I4B), INTENT(OUT) :: info
  !! status, see above
  TYPE(CSRMatrix_), OPTIONAL, INTENT(INOUT) :: massMat
  !! second matrix of the generalized problem
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: eigenVec(:, :)
  !! eigenvectors, n by nev, 0 for values that did not converge
  REAL(DFP), OPTIONAL, INTENT(IN) :: sigma
  !! shift of mode 3, default 0

  CHARACTER(1) :: bmat
  INTEGER(I4B) :: ido, lworkl, ldv, iparam(11), ipntr(11), n, nconv, &
                  ix, iy, ibx
  REAL(DFP) :: sigma0, d(nev)
  REAL(DFP), ALLOCATABLE :: resid(:), v(:, :), workd(:), workl(:), &
                            z(:, :), rhs(:)
  LOGICAL(LGT), ALLOCATABLE :: SELECT(:)
  LOGICAL(LGT) :: isError, isFactored0, isMass, isVec, isShift
  TYPE(CSRMatrix_) :: shiftMat
  TYPE(String) :: err_msg

  ans = 0.0_DFP
  n = SIZE(mat, 1)
  isMass = PRESENT(massMat)
  isVec = PRESENT(eigenVec)
  IF (isVec) eigenVec = 0.0_DFP
  sigma0 = INPUT(default=0.0_DFP, option=sigma)
  isShift = isInvert .AND. ABS(sigma0) .GT. 0.0_DFP

  ! without ARPACK (or SuperLU for modes 2 and 3) info is not 0 here, so
  ! the ARPACK part below is never reached (easifem/base#997)
  CALL CheckLibraries(isInvert=isInvert .OR. isMass, routine=routine, &
                      ierr=info)
  IF (info .NE. 0) RETURN

  CALL CheckArpackSizes(n=n, nev=nev, ncv=ncv, routine=routine, ierr=info)
  IF (info .NE. 0) RETURN

#ifdef USE_ARPACK
  lworkl = ncv * (ncv + 8)
  ALLOCATE (resid(n), v(n, ncv), workd(3 * n), workl(lworkl), &
            SELECT(ncv), rhs(n))
  ldv = SIZE(v, 1)
  ido = 0
  info = 0
  bmat = "I"
  IF (isMass) bmat = "G"
  IF (isShift) CALL SetShiftMatrix(obj=shiftMat, mat=mat, sigma=sigma0, &
                                   massMat=massMat)
  isError = .FALSE.
  isFactored0 = .FALSE.

  iparam = 0
  iparam(1) = 1  !! ishift
  iparam(3) = maxIter  !! maxiter
  iparam(4) = 1  !! nb
  IF (isInvert) THEN
    iparam(7) = 3  !! mode, shift-invert
  ELSE IF (isMass) THEN
    iparam(7) = 2  !! mode, generalized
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

    ! ix, iy: first entries of x and y = OP(x) in workd
    ix = ipntr(1)
    iy = ipntr(2)

    SELECT CASE (ido)
    CASE (-1, 1)
      rhs = workd(ix:ix + n - 1)

      IF (isMass .AND. isInvert) THEN
        ! y = inv(mat - sigma massMat) massMat x; for ido = 1 ARPACK
        ! already has massMat x, and ipntr(3) points to it
        IF (ido .EQ. 1) THEN
          ibx = ipntr(3)
          rhs = workd(ibx:ibx + n - 1)
        ELSE
          CALL MatVec(obj=massMat, x=workd(ix:ix + n - 1), y=rhs)
        END IF

      ELSE IF (isMass) THEN
        ! y = inv(massMat) mat x; dsaupd also wants mat x in place of x
        CALL MatVec(obj=mat, x=workd(ix:ix + n - 1), y=rhs)
        workd(ix:ix + n - 1) = rhs
      END IF

      IF (isShift) THEN
        CALL ApplyOperator(mat=shiftMat, isInvert=.TRUE., &
                           isFactored=isFactored0, x=rhs, &
                           y=workd(iy:iy + n - 1), routine=routine, &
                           ierr=info)
      ELSE IF (isMass .AND. .NOT. isInvert) THEN
        CALL ApplyOperator(mat=massMat, isInvert=.TRUE., &
                           isFactored=isFactored0, x=rhs, &
                           y=workd(iy:iy + n - 1), routine=routine, &
                           ierr=info)
      ELSE
        CALL ApplyOperator(mat=mat, isInvert=isInvert, &
                           isFactored=isFactored0, x=rhs, &
                           y=workd(iy:iy + n - 1), routine=routine, &
                           ierr=info)
      END IF

    CASE (2)
      ! only for the generalized problem
      CALL MatVec(obj=massMat, x=workd(ix:ix + n - 1), &
                  y=workd(iy:iy + n - 1))

    CASE DEFAULT
      EXIT saupdLoop
    END SELECT

    IF (info .NE. 0) THEN
      isError = .TRUE.
      EXIT saupdLoop
    END IF
  END DO saupdLoop

  IF (isShift) CALL DEALLOCATE (shiftMat)

  ! dsaupd failed, its state is not valid for dseupd
  IF (isError) THEN
    DEALLOCATE (resid, v, workd, workl, SELECT, rhs)
    RETURN
  END IF

  nconv = MIN(MAX(iparam(5), 0), nev)

  d = 0.0_DFP
  ALLOCATE (z(n, nev))
  CALL F77_SEUPD( &
    & rvec=isVec, howmny='All', SELECT=SELECT, &
    & d=d, z=z, ldz=n, sigma=sigma0, &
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
    IF (isVec) eigenVec(1:n, 1:nconv) = z(1:n, 1:nconv)
    info = nev - nconv
  END IF

  DEALLOCATE (resid, v, workd, workl, SELECT, rhs, z)
#endif
END SUBROUTINE SymEigenValArpack

!----------------------------------------------------------------------------
!                                                              SetShiftMatrix
!----------------------------------------------------------------------------

! Builds obj = mat - sigma * massMat. If massMat is absent, it is the
! identity matrix. The two matrices can have different sparsity.

SUBROUTINE SetShiftMatrix(obj, mat, sigma, massMat)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  !! the shifted matrix
  TYPE(CSRMatrix_), INTENT(IN) :: mat
  !! real symmetric sparse matrix
  REAL(DFP), INTENT(IN) :: sigma
  !! shift
  TYPE(CSRMatrix_), OPTIONAL, INTENT(IN) :: massMat
  !! second matrix of the generalized problem

  TYPE(CSRMatrix_) :: identityMat
  INTEGER(I4B) :: ii, n

  IF (PRESENT(massMat)) THEN
    CALL Initiate(obj=obj, obj1=mat, obj2=massMat, scale=-sigma)
    RETURN
  END IF

  n = SIZE(mat, 1)
  CALL Initiate(obj=identityMat, A=[(1.0_DFP, ii=1, n)], &
                IA=[(ii, ii=1, n + 1)], JA=[(ii, ii=1, n)])
  CALL Initiate(obj=obj, obj1=mat, obj2=identityMat, scale=-sigma)
  CALL DEALLOCATE (identityMat)
END SUBROUTINE SetShiftMatrix

!----------------------------------------------------------------------------
!                                                             CheckLibraries
!----------------------------------------------------------------------------

! Checks that base is built with the libraries the eigensolver needs:
! ARPACK always, SuperLU for the modes with a linear solve (isInvert).
! ierr is 0 if they are there, else ARPACK_NOT_LINKED or
! SUPERLU_NOT_LINKED. An error message goes to stderr.

SUBROUTINE CheckLibraries(isInvert, routine, ierr)
  LOGICAL(LGT), INTENT(IN) :: isInvert
  !! true if the mode solves linear systems, which needs SuperLU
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

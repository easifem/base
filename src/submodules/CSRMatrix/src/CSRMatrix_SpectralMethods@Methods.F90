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
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: SymLanczos_
USE BaseMethod
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE SymLanczos_Method, ONLY: Iterate
IMPLICIT NONE

! info returned when a linear solve of the shift-invert mode fails
INTEGER(I4B), PARAMETER :: LINSOLVE_ERROR = -100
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

CALL SymEigenLanczos(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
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

CALL SymEigenLanczos(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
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

CALL SymEigenLanczos(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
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

CALL SymEigenLanczos(mat=mat, nev=nev, which0=which0, ncv=ncv0, &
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
! shapes, sets the defaults and calls SymEigenLanczos. Then it sorts
! the converged eigenvalues in increasing order. The meaning of info is
! that of SymEigenLanczos, or SHAPE_ERROR.

SUBROUTINE SymEigenPairs(mat, eigenVal, which0, isInvert, routine, info, &
                         massMat, eigenVec, sigma, NCV, maxIter, tol)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  !! real symmetric sparse matrix
  REAL(DFP), INTENT(OUT) :: eigenVal(:)
  !! eigenvalues, its size is the number of eigenvalues requested
  CHARACTER(2), INTENT(IN) :: which0
  !! which of the Lanczos solver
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

  CALL SymEigenLanczos( &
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
!                                                              SymEigenLanczos
!----------------------------------------------------------------------------

! Finds nev eigenvalues, and optionally the eigenvectors, with the
! Lanczos solver SymLanczos_Method. The problem is mat x = lambda x, or
! mat x = lambda massMat x if massMat is present. All Sym*EigenVal and
! Sym*Eigen routines use it, so they handle errors in the same way
! (easifem/base#996).
!
! - isInvert = .FALSE., no massMat: mode 1, the solver works on mat.
! - isInvert = .FALSE., massMat: mode 2, the solver works on
!   inv(massMat) mat.
! - isInvert = .TRUE.: mode 3, the solver works on
!   inv(mat - sigma massMat), where massMat is the identity if it is
!   absent.
!
! In modes 2 and 3 the first LinSolve factors the current values of the
! matrix (easifem/base#703), the next ones reuse the factors.
!
! Errors are reported with ErrorMsg on stderr; the routine never stops.
! info is 0 on success, > 0 the number of values that did not converge
! (they are 0 in ans), < 0 an error (ans = 0): -1, -2, -3 for n, nev,
! ncv (CheckLanczosSizes), LINSOLVE_ERROR for a failed linear solve,
! SUPERLU_NOT_LINKED if base is built without SuperLU (CheckLibraries),
! else the code of Iterate or GetEigenPairs of SymLanczos_Method.

SUBROUTINE SymEigenLanczos(mat, nev, which0, ncv, maxIter, tol, &
                             isInvert, routine, ans, info, massMat, &
                             eigenVec, sigma)
  TYPE(CSRMatrix_), INTENT(INOUT) :: mat
  !! real symmetric sparse matrix
  INTEGER(I4B), INTENT(IN) :: nev
  !! number of eigenvalues requested
  CHARACTER(2), INTENT(IN) :: which0
  !! which of the Lanczos solver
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

  TYPE(SymLanczos_) :: solver
  TYPE(CSRMatrix_) :: shiftMat
  INTEGER(I4B) :: mode, n, nconv, task
  REAL(DFP) :: sigma0, rhs(SIZE(mat, 1))
  LOGICAL(LGT) :: isFactored0, isMass, isVec, isShift

  ans = 0.0_DFP
  n = SIZE(mat, 1)
  isMass = PRESENT(massMat)
  isVec = PRESENT(eigenVec)
  IF (isVec) eigenVec = 0.0_DFP
  sigma0 = INPUT(default=0.0_DFP, option=sigma)
  isShift = isInvert .AND. ABS(sigma0) .GT. 0.0_DFP

  ! modes 2 and 3 need SuperLU (easifem/base#997)
  CALL CheckLibraries(isInvert=isInvert .OR. isMass, routine=routine, &
                      ierr=info)
  IF (info .NE. 0) RETURN

  CALL CheckLanczosSizes(n=n, nev=nev, ncv=ncv, routine=routine, ierr=info)
  IF (info .NE. 0) RETURN

  mode = 1
  IF (isMass) mode = 2
  IF (isInvert) mode = 3
  CALL Initiate(obj=solver, n=n, nev=nev, which=which0, ncv=ncv, &
                mode=mode, isGeneralized=isMass, maxIter=maxIter, tol=tol)

  IF (isShift) CALL SetShiftMatrix(obj=shiftMat, mat=mat, sigma=sigma0, &
                                   massMat=massMat)
  isFactored0 = .FALSE.

  iterateLoop: DO
    CALL Iterate(solver, task)
    IF (task .EQ. opt%done) EXIT iterateLoop
    ASSOCIATE (x => solver%workd(:, solver%ix), &
               y => solver%workd(:, solver%iy))

      SELECT CASE (task)
      CASE (opt%applyB)
        ! only for the generalized problem
        CALL MatVec(obj=massMat, x=x, y=y)

      CASE DEFAULT
        rhs = x

        IF (isMass .AND. isInvert) THEN
          ! y = inv(mat - sigma massMat) massMat x; for the task applyOp
          ! the solver already has massMat x
          IF (task .EQ. opt%applyOp) THEN
            rhs = solver%workd(:, solver%ibx)
          ELSE
            CALL MatVec(obj=massMat, x=x, y=rhs)
          END IF

        ELSE IF (isMass) THEN
          ! y = inv(massMat) mat x; the solver also wants mat x in place
          ! of x
          CALL MatVec(obj=mat, x=x, y=rhs)
          x = rhs
        END IF

        IF (isShift) THEN
          CALL ApplyOperator(mat=shiftMat, isInvert=.TRUE., &
                             isFactored=isFactored0, x=rhs, y=y, &
                             routine=routine, ierr=info)
        ELSE IF (mode .EQ. 2) THEN
          CALL ApplyOperator(mat=massMat, isInvert=.TRUE., &
                             isFactored=isFactored0, x=rhs, y=y, &
                             routine=routine, ierr=info)
        ELSE
          CALL ApplyOperator(mat=mat, isInvert=isInvert, &
                             isFactored=isFactored0, x=rhs, y=y, &
                             routine=routine, ierr=info)
        END IF
      END SELECT
    END ASSOCIATE
    IF (info .NE. 0) EXIT iterateLoop
  END DO iterateLoop

  IF (isShift) CALL DEALLOCATE (shiftMat)

  ! a linear solve failed, the message is already printed
  IF (info .NE. 0) RETURN

  IF (solver%info .LT. 0) THEN
    info = solver%info
    CALL ErrorMsg(msg="the Lanczos solver failed, info = "// &
                  tostring(info), file=__FILE__, routine=routine, &
                  line=__LINE__, unitno=stderr)
    RETURN
  END IF

  ! the values that converged are still usable
  nconv = solver%numConverged
  IF (solver%info .GT. 0) THEN
    CALL WarningMsg(msg="the Lanczos solver stopped after "// &
                    tostring(solver%numIter)//" iterations, "// &
                    tostring(nconv)//" of "//tostring(nev)// &
                    " eigenvalues converged", file=__FILE__, &
                    routine=routine, line=__LINE__, unitno=stderr)
  END IF
  IF (nconv .EQ. 0) THEN
    info = nev
    RETURN
  END IF

  ! only the first nconv values are converged, the others stay 0
  IF (isVec) THEN
    CALL GetEigenPairs(solver, d=ans, z=eigenVec, sigma=sigma0, info=info)
  ELSE
    CALL GetEigenPairs(solver, d=ans, sigma=sigma0, info=info)
  END IF

  IF (info .NE. 0) THEN
    ans = 0.0_DFP
    IF (isVec) eigenVec = 0.0_DFP
    CALL ErrorMsg(msg="GetEigenPairs of the Lanczos solver failed, "// &
                  "info = "//tostring(info), file=__FILE__, &
                  routine=routine, line=__LINE__, unitno=stderr)
    RETURN
  END IF
  info = nev - nconv
END SUBROUTINE SymEigenLanczos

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

! Checks that base is built with SuperLU, which the modes with a linear
! solve (isInvert) need. ierr is 0 if it is there or not needed, else
! SUPERLU_NOT_LINKED. An error message goes to stderr.

SUBROUTINE CheckLibraries(isInvert, routine, ierr)
  LOGICAL(LGT), INTENT(IN) :: isInvert
  !! true if the mode solves linear systems, which needs SuperLU
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the message
  INTEGER(I4B), INTENT(OUT) :: ierr
  !! 0 or SUPERLU_NOT_LINKED

  ierr = 0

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

! Applies the operator of the solver mode to x.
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
!                                                            CheckLanczosSizes
!----------------------------------------------------------------------------

! Checks the sizes against the limits of the Lanczos solver.
! ierr is 0 if the sizes are valid. Otherwise it is the code of the
! solver: -1 for n, -2 for nev, -3 for ncv.
! An error message goes to stderr.

SUBROUTINE CheckLanczosSizes(n, nev, ncv, routine, ierr)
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
END SUBROUTINE CheckLanczosSizes

!----------------------------------------------------------------------------
!                                                           GetSmallestWhich
!----------------------------------------------------------------------------

! Maps which of SymSmallestEigenVal to that of the solver.
! The shift-invert mode works on inv(mat), so "SA" becomes "LA" and
! "SM" becomes "LM". The default is "SA". Case does not matter.
! Any other value gives ierr = -5 (the solver code for a bad which)
! and an error message on stderr.

SUBROUTINE GetSmallestWhich(which, routine, which0, ierr)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: which
  !! which of SymSmallestEigenVal, "SA" or "SM"
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine, for the message
  CHARACTER(2), INTENT(OUT) :: which0
  !! which of the solver on inv(mat), "LA" or "LM"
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

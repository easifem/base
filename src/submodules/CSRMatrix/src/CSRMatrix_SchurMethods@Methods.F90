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
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: SymLanczos_
USE BaseMethod
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE SymLanczos_Method, ONLY: Iterate
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                   AMatVec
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
!                                                                SchurMatVec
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
!                                                   SymSchurLargestEigenVal1
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSchurLargestEigenVal1
! The case nev = 1 of SymSchurLargestEigenVal2; the default NCV and
! info are the same (easifem/base#1020)
REAL(DFP) :: ans2(1)

ans2 = SymSchurLargestEigenVal2(A=A, B=B, nev=1_I4B, which=which, &
                                NCV=NCV, maxIter=maxIter, tol=tol, &
                                info=info)
ans = ans2(1)
END PROCEDURE SymSchurLargestEigenVal1

!----------------------------------------------------------------------------
!                                                   SymSchurLargestEigenVal2
!----------------------------------------------------------------------------

MODULE PROCEDURE SymSchurLargestEigenVal2
CHARACTER(*), PARAMETER :: myName = "SymSchurLargestEigenVal2"
INTEGER(I4B) :: iinfo, n, ncv0, nconv, task
CHARACTER(2) :: which0
TYPE(SymLanczos_) :: solver

ans = 0.0_DFP
which0 = INPUT(default="LA", option=which)
n = SIZE(B, 2)
ncv0 = INPUT(default=MIN(MAX(20_I4B, 2 * nev + 1), n), option=ncv)

CALL CheckLanczosSizes(n=n, nev=nev, ncv=ncv0, routine=myName, &
                       ierr=iinfo)
IF (PRESENT(info)) info = iinfo
IF (iinfo .NE. 0) RETURN

CALL Initiate(obj=solver, n=n, nev=nev, which=which0, ncv=ncv0, &
              maxIter=INPUT(option=maxIter, default=10 * n), &
              tol=INPUT(option=tol, default=zero))

iterateLoop: DO
  CALL Iterate(solver, task)
  IF (task .EQ. opt%done) EXIT iterateLoop
  CALL SchurMatVec(A=A, B=B, x=solver%workd(:, solver%ix), &
                   y=solver%workd(:, solver%iy), isTranspose=.FALSE.)
END DO iterateLoop

IF (solver%info .LT. 0) THEN
  IF (PRESENT(info)) info = solver%info
  CALL ErrorMsg(msg="the Lanczos solver failed, info = "// &
                tostring(solver%info), file=__FILE__, routine=myName, &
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
                  routine=myName, line=__LINE__, unitno=stderr)
END IF
IF (PRESENT(info)) info = nev - nconv
IF (nconv .EQ. 0) RETURN

! only the first nconv values are converged, the others stay 0
CALL GetEigenPairs(solver, d=ans, info=iinfo)
IF (iinfo .NE. 0) THEN
  ans = 0.0_DFP
  IF (PRESENT(info)) info = iinfo
  CALL ErrorMsg(msg="GetEigenPairs of the Lanczos solver failed, "// &
                "info = "//tostring(iinfo), file=__FILE__, &
                routine=myName, line=__LINE__, unitno=stderr)
END IF
END PROCEDURE SymSchurLargestEigenVal2

!----------------------------------------------------------------------------
!                                                            CheckLanczosSizes
!----------------------------------------------------------------------------

! Checks the sizes against the limits of the Lanczos solver.
! ierr is 0 if the sizes are valid. Otherwise it is the code of the
! solver: -1 for n, -2 for nev, -3 for ncv.
! An error message goes to stderr.

SUBROUTINE CheckLanczosSizes(n, nev, ncv, routine, ierr)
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
END SUBROUTINE CheckLanczosSizes

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

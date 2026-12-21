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
! summary: Implementation of the restart iteration

SUBMODULE(Arnoldi_Method) IterateMethods
USE ArnoldiBase_Method, ONLY: GetBNorm
USE ArnoldiBase_Method, ONLY: GetStartVector
USE ArnoldiBase_Method, ONLY: orthTol
USE ArnoldiBase_Method, ONLY: RequestProduct
USE ArnoldiBase_Method, ONLY: StartClock
USE ArnoldiBase_Method, ONLY: StopClock
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_SCAL
USE LapackAuxUtility, ONLY: F77_LANHS
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_LASCL
USE RitzSortUtility, ONLY: SortRitzComplex
IMPLICIT NONE

! steps of RestartLoop
INTEGER(I4B), PARAMETER :: stageStart = 0
INTEGER(I4B), PARAMETER :: stageFirstExtend = 1
INTEGER(I4B), PARAMETER :: stageExtend = 2
INTEGER(I4B), PARAMETER :: stageShift = 3
INTEGER(I4B), PARAMETER :: stageNorm = 4
INTEGER(I4B), PARAMETER :: stageDone = 5

! steps of ExtendFactorization
INTEGER(I4B), PARAMETER :: extendBegin = 0
INTEGER(I4B), PARAMETER :: extendColumn = 1
INTEGER(I4B), PARAMETER :: extendRestart = 2
INTEGER(I4B), PARAMETER :: extendNormalize = 3
INTEGER(I4B), PARAMETER :: extendAfterOp = 4
INTEGER(I4B), PARAMETER :: extendProject = 5
INTEGER(I4B), PARAMETER :: extendCheck = 6
INTEGER(I4B), PARAMETER :: extendRefine = 7
INTEGER(I4B), PARAMETER :: extendColumnEnd = 8

! columns of workd in ExtendFactorization
INTEGER(I4B), PARAMETER :: colB = 1
!! B times the residual or the new vector
INTEGER(I4B), PARAMETER :: colR = 2
!! result of OP, and workspace
INTEGER(I4B), PARAMETER :: colV = 3
!! new vector

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Iterate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Iterate1
IF (obj%info .LT. 0 .OR. .NOT. ALLOCATED(obj%v)) THEN
  task = opt%done
  RETURN
END IF

CALL StopClock(obj%ArnoldiBase_)
CALL RestartLoop(obj, task)
CALL StartClock(obj%ArnoldiBase_, task)
END PROCEDURE obj_Iterate1

!----------------------------------------------------------------------------
!                                                                RestartLoop
!----------------------------------------------------------------------------

! Runs the restart iterations. This is the ARPACK routine dnaup2.
SUBROUTINE RestartLoop(obj, task)
  TYPE(Arnoldi_), INTENT(INOUT) :: obj
  !! solver
  INTEGER(I4B), INTENT(OUT) :: task
  !! what the caller has to do

  INTEGER(I4B) :: ierr
  LOGICAL(LGT) :: isDone

  DO
    SELECT CASE (obj%stage)

    CASE (stageStart)
      CALL GetStartVector(obj%ArnoldiBase_, 1_I4B, obj%isStartVec, 1_I4B, &
                          obj%v, obj%resid, obj%workd, ierr, task)
      IF (task .NE. opt%done) RETURN
      IF (obj%rnorm .EQ. 0.0_DFP) THEN
        obj%info = -9
        obj%stage = stageDone
        CYCLE
      END IF
      obj%kev = obj%nev
      obj%np = obj%ncv - obj%nev
      obj%stage = stageFirstExtend

    CASE (stageFirstExtend)
      ! factorization with nev vectors
      CALL ExtendFactorization(obj, 0_I4B, obj%nev, ierr, task)
      IF (task .NE. opt%done) RETURN
      IF (ierr .GT. 0) THEN
        CALL StopEarly(ierr)
        CYCLE
      END IF
      obj%numIter = 1
      obj%stage = stageExtend

    CASE (stageExtend)
      ! factorization with ncv vectors
      CALL ExtendFactorization(obj, obj%kev, obj%np, ierr, task)
      IF (task .NE. opt%done) RETURN
      IF (ierr .GT. 0) THEN
        CALL StopEarly(ierr)
        CYCLE
      END IF

      CALL SelectShifts(obj, isDone)
      IF (isDone) THEN
        obj%stage = stageDone
        CYCLE
      END IF

      obj%stage = stageShift
      IF (obj%isUserShift) THEN
        obj%numShift = obj%np
        task = opt%getShifts
        RETURN
      END IF

    CASE (stageShift)
      CALL ApplyShifts(kev=obj%kev, shiftr=obj%shiftr(1:obj%np), &
                       shifti=obj%shifti(1:obj%np), &
                       v=obj%v, h=obj%h, resid=obj%resid, q=obj%q, &
                       workd=obj%workd)
      obj%stage = stageNorm
      IF (obj%isGeneralized) THEN
        obj%workd(:, 2) = obj%resid
        CALL RequestProduct(obj%ArnoldiBase_, opt%applyB, 2_I4B, 1_I4B, task)
        RETURN
      END IF
      obj%workd(:, 1) = obj%resid

    CASE (stageNorm)
      obj%rnorm = GetBNorm(obj%isGeneralized, obj%resid, obj%workd(:, 1))
      obj%numIter = obj%numIter + 1
      ! ApplyShifts may have kept one more vector
      obj%np = obj%ncv - obj%kev
      obj%stage = stageExtend

    CASE DEFAULT
      task = opt%done
      RETURN

    END SELECT
  END DO

CONTAINS

! The factorization could not be completed
SUBROUTINE StopEarly(factorSize)
  INTEGER(I4B), INTENT(IN) :: factorSize
  !! size that was reached
  obj%factorSize = factorSize
  obj%info = -9999
  obj%stage = stageDone
END SUBROUTINE StopEarly
END SUBROUTINE RestartLoop

!----------------------------------------------------------------------------
!                                                               SelectShifts
!----------------------------------------------------------------------------

! Tests convergence. If the solver has not converged, selects the shifts.
SUBROUTINE SelectShifts(obj, isDone)
  TYPE(Arnoldi_), INTENT(INOUT) :: obj
  !! solver
  LOGICAL(LGT), INTENT(OUT) :: isDone
  !! true if the iteration has finished

  INTEGER(I4B) :: ierr, kev0, numZero, numWanted

  isDone = .TRUE.
  CALL GetRitzValues(rnorm=obj%rnorm, h=obj%h, ritzr=obj%ritzr, &
                     ritzi=obj%ritzi, bounds=obj%bounds, q=obj%q, info=ierr)
  IF (ierr .NE. 0) THEN
    obj%info = -8
    RETURN
  END IF

  ! GetEigenPairs needs the original order
  obj%ritzr0 = obj%ritzr
  obj%ritzi0 = obj%ritzi
  obj%bounds0 = obj%bounds

  ! One more value is wanted if a conjugate pair would be split
  obj%kev = obj%nev
  obj%np = obj%ncv - obj%nev
  CALL SortAndShift()
  numWanted = obj%kev
  obj%numConverged = GetNumConverged( &
                     ritzr=obj%ritzr(obj%np + 1:), &
                     ritzi=obj%ritzi(obj%np + 1:), &
                     bounds=obj%bounds(obj%np + 1:), tol=obj%tol)

  ! a Ritz value with a zero error estimate is no useful shift
  numZero = COUNT(obj%bounds(1:obj%np) .EQ. 0.0_DFP)
  obj%np = obj%np - numZero
  obj%kev = obj%kev + numZero

  IF (obj%numConverged .GE. numWanted .OR. obj%numIter .GT. obj%maxIter &
      .OR. obj%np .EQ. 0) THEN
    IF (obj%numConverged .LT. numWanted) THEN
      IF (obj%numIter .GT. obj%maxIter) obj%info = 1
      IF (obj%np .EQ. 0) obj%info = 3
    END IF
    CALL SortFinal(obj, numWanted)
    RETURN
  END IF
  isDone = .FALSE.

  IF (.NOT. obj%isUserShift) THEN
    ! keep more vectors as values converge, to avoid stagnation
    kev0 = obj%kev
    obj%kev = obj%kev + MIN(obj%numConverged, obj%np / 2)
    IF (obj%kev .EQ. 1 .AND. obj%ncv .GE. 6) THEN
      obj%kev = obj%ncv / 2
    ELSE IF (obj%kev .EQ. 1 .AND. obj%ncv .GT. 3) THEN
      obj%kev = 2
    END IF
    obj%kev = MIN(obj%kev, obj%ncv - 2)
    obj%np = obj%ncv - obj%kev
    IF (kev0 .LT. obj%kev) CALL SortAndShift()
    ! np may have grown after the last sort
    obj%shiftr(1:obj%np) = obj%ritzr(1:obj%np)
    obj%shifti(1:obj%np) = obj%ritzi(1:obj%np)
  END IF

CONTAINS

SUBROUTINE SortAndShift()
  IF (obj%isUserShift) THEN
    CALL GetShifts(which=obj%which, kev=obj%kev, np=obj%np, &
                   ritzr=obj%ritzr, ritzi=obj%ritzi, bounds=obj%bounds)
  ELSE
    CALL GetShifts(which=obj%which, kev=obj%kev, np=obj%np, &
                   ritzr=obj%ritzr, ritzi=obj%ritzi, bounds=obj%bounds, &
                   shiftr=obj%shiftr, shifti=obj%shifti)
  END IF
END SUBROUTINE SortAndShift
END SUBROUTINE SelectShifts

!----------------------------------------------------------------------------
!                                                                  SortFinal
!----------------------------------------------------------------------------

! Puts the converged Ritz values first
SUBROUTINE SortFinal(obj, numWanted)
  TYPE(Arnoldi_), INTENT(INOUT) :: obj
  !! solver
  INTEGER(I4B), INTENT(IN) :: numWanted
  !! number of wanted values

  INTEGER(I4B) :: ii
  CHARACTER(2) :: opposite, first

  ! Wanted values first. The sort by another key puts conjugate pairs side by
  ! side.
  opposite = obj%which
  opposite(1:1) = MERGE("S", "L", obj%which(1:1) .EQ. "L")
  first = opposite
  first(2:2) = MERGE("R", "M", obj%which(2:2) .EQ. "M")
  CALL SortRitzComplex(first, obj%ritzr, obj%ritzi, obj%bounds)
  CALL SortRitzComplex(opposite, obj%ritzr, obj%ritzi, obj%bounds)

  ! among them, those with the smallest relative error first
  DO ii = 1, numWanted
    obj%bounds(ii) = obj%bounds(ii) / GetScale(obj%ritzr(ii), obj%ritzi(ii))
  END DO
  CALL SortRitzComplex("LR", obj%bounds(1:numWanted), &
                       obj%ritzr(1:numWanted), obj%ritzi(1:numWanted))
  DO ii = 1, numWanted
    obj%bounds(ii) = obj%bounds(ii) * GetScale(obj%ritzr(ii), obj%ritzi(ii))
  END DO

  ! the converged values in the wanted order
  CALL SortRitzComplex(obj%which, obj%ritzr(1:obj%numConverged), &
                       obj%ritzi, obj%bounds)

CONTAINS

! Magnitude of a Ritz value, but not too close to zero
PURE FUNCTION GetScale(ritzr, ritzi) RESULT(ans)
  REAL(DFP), INTENT(IN) :: ritzr
  !! real part
  REAL(DFP), INTENT(IN) :: ritzi
  !! imaginary part
  REAL(DFP) :: ans
  ans = MAX((0.5_DFP * EPSILON(1.0_DFP))**(2.0_DFP / 3.0_DFP), &
            F77_LAPY2(ritzr, ritzi))
END FUNCTION GetScale
END SUBROUTINE SortFinal

!----------------------------------------------------------------------------
!                                                        ExtendFactorization
!----------------------------------------------------------------------------

! Adds np vectors to a factorization with k vectors. This is the ARPACK
! routine dnaitr.
SUBROUTINE ExtendFactorization(obj, k, np, info, task)
  TYPE(Arnoldi_), INTENT(INOUT) :: obj
  !! solver
  INTEGER(I4B), INTENT(IN) :: k
  !! current number of vectors
  INTEGER(I4B), INTENT(IN) :: np
  !! number of vectors to add
  INTEGER(I4B), INTENT(OUT) :: info
  !! 0 on success, otherwise the size that was reached
  INTEGER(I4B), INTENT(OUT) :: task
  !! what the caller has to do

  INTEGER(I4B) :: ierr, n, jj
  REAL(DFP) :: rnorm1
  REAL(DFP) :: coeff(obj%ncv)
  REAL(DFP), PARAMETER :: safeMin = TINY(1.0_DFP)

  info = 0
  n = obj%n

  DO
    jj = obj%jj

    SELECT CASE (obj%extendStage)

    CASE (extendBegin)
      obj%jj = k + 1
      obj%extendStage = extendColumn

    CASE (extendColumn)
      obj%extendStage = extendNormalize
      obj%betaj = obj%rnorm
      IF (obj%rnorm .LE. 0.0_DFP) THEN
        ! The basis is an invariant subspace. Go on with a new random vector
        ! that is orthogonal to it.
        obj%numRestart = obj%numRestart + 1
        obj%numTry = 1
        obj%betaj = 0.0_DFP
        obj%extendStage = extendRestart
      END IF

    CASE (extendRestart)
      CALL GetStartVector(obj%ArnoldiBase_, obj%numTry, .FALSE., jj, obj%v, &
                          obj%resid, obj%workd, ierr, task)
      IF (task .NE. opt%done) RETURN
      IF (ierr .LT. 0) THEN
        obj%numTry = obj%numTry + 1
        IF (obj%numTry .LE. 3) CYCLE
        info = jj - 1
        EXIT
      END IF
      obj%extendStage = extendNormalize

    CASE (extendNormalize)
      ! new basis vector
      obj%v(:, jj) = obj%resid
      IF (obj%rnorm .GE. safeMin) THEN
        CALL F77_SCAL(n, 1.0_DFP / obj%rnorm, obj%v(:, jj), 1_I4B)
        CALL F77_SCAL(n, 1.0_DFP / obj%rnorm, obj%workd(:, colB), 1_I4B)
      ELSE
        CALL F77_LASCL("G", 0_I4B, 0_I4B, obj%rnorm, 1.0_DFP, n, 1_I4B, &
                       obj%v(:, jj), n, ierr)
        CALL F77_LASCL("G", 0_I4B, 0_I4B, obj%rnorm, 1.0_DFP, n, 1_I4B, &
                       obj%workd(:, colB), n, ierr)
      END IF
      obj%workd(:, colV) = obj%v(:, jj)
      obj%ibx = colB
      obj%extendStage = extendAfterOp
      CALL RequestProduct(obj%ArnoldiBase_, opt%applyOp, colV, colR, task)
      RETURN

    CASE (extendAfterOp)
      obj%resid = obj%workd(:, colR)
      obj%extendStage = extendProject
      IF (obj%isGeneralized) THEN
        CALL RequestProduct(obj%ArnoldiBase_, opt%applyB, colR, colB, task)
        RETURN
      END IF
      obj%workd(:, colB) = obj%resid

    CASE (extendProject)
      ! make the residual orthogonal to the basis
      obj%wnorm = GetBNorm(obj%isGeneralized, obj%resid, obj%workd(:, colB))
      CALL Orthogonalize()
      obj%h(1:jj, jj) = coeff(1:jj)
      IF (jj .GT. 1) obj%h(jj, jj - 1) = obj%betaj
      obj%numPass = 0
      obj%extendStage = extendCheck
      CALL MultiplyByB(task)
      IF (task .EQ. opt%applyB) RETURN

    CASE (extendCheck)
      obj%rnorm = GetBNorm(obj%isGeneralized, obj%resid, obj%workd(:, colB))
      IF (obj%rnorm .GT. orthTol * obj%wnorm) THEN
        obj%extendStage = extendColumnEnd
        CYCLE
      END IF
      obj%numReorth = obj%numReorth + 1
      CALL Correct()
      IF (task .EQ. opt%applyB) RETURN

    CASE (extendRefine)
      rnorm1 = GetBNorm(obj%isGeneralized, obj%resid, obj%workd(:, colB))
      IF (rnorm1 .GT. orthTol * obj%rnorm) THEN
        obj%rnorm = rnorm1
        obj%extendStage = extendColumnEnd
        CYCLE
      END IF
      obj%numRefine = obj%numRefine + 1
      obj%rnorm = rnorm1
      obj%numPass = obj%numPass + 1
      IF (obj%numPass .LE. 1) THEN
        CALL Correct()
        IF (task .EQ. opt%applyB) RETURN
        CYCLE
      END IF
      ! the residual lies in the span of the basis
      obj%resid = 0.0_DFP
      obj%rnorm = 0.0_DFP
      obj%extendStage = extendColumnEnd

    CASE (extendColumnEnd)
      obj%jj = jj + 1
      IF (obj%jj .GT. k + np) THEN
        CALL RemoveNegligible()
        EXIT
      END IF
      obj%extendStage = extendColumn

    END SELECT
  END DO

  obj%extendStage = extendBegin
  task = opt%done

CONTAINS

! resid = resid - V V^T B resid, the coefficients go to coeff
SUBROUTINE Orthogonalize()
  CALL F77_GEMV("T", n, jj, 1.0_DFP, obj%v, n, obj%workd(:, colB), 1_I4B, &
                0.0_DFP, coeff, 1_I4B)
  CALL F77_GEMV("N", n, jj, -1.0_DFP, obj%v, n, coeff, 1_I4B, 1.0_DFP, &
                obj%resid, 1_I4B)
END SUBROUTINE Orthogonalize

! One step of iterative refinement
SUBROUTINE Correct()
  CALL Orthogonalize()
  obj%h(1:jj, jj) = obj%h(1:jj, jj) + coeff(1:jj)
  obj%extendStage = extendRefine
  CALL MultiplyByB(task)
END SUBROUTINE Correct

! Sets negligible subdiagonal entries of H to zero
SUBROUTINE RemoveNegligible()
  INTEGER(I4B) :: ii
  REAL(DFP) :: tst, smallNum, work(obj%ncv)

  smallNum = safeMin * (n / EPSILON(1.0_DFP))
  DO ii = MAX(1, k), k + np - 1
    tst = ABS(obj%h(ii, ii)) + &
          ABS(obj%h(ii + 1, ii + 1))
    IF (tst .EQ. 0.0_DFP) &
      tst = F77_LANHS("1", k + np, obj%h, obj%ncv, work)
    IF (ABS(obj%h(ii + 1, ii)) .LE. &
        MAX(EPSILON(1.0_DFP) * tst, smallNum)) obj%h(ii + 1, ii) = 0.0_DFP
  END DO
END SUBROUTINE RemoveNegligible

! Column colB of workd = B * resid
SUBROUTINE MultiplyByB(newTask)
  INTEGER(I4B), INTENT(OUT) :: newTask
  !! `applyB` if the caller has to do it
  newTask = opt%start
  IF (obj%isGeneralized) THEN
    obj%workd(:, colR) = obj%resid
    CALL RequestProduct(obj%ArnoldiBase_, opt%applyB, colR, colB, newTask)
  ELSE
    obj%workd(:, colB) = obj%resid
  END IF
END SUBROUTINE MultiplyByB
END SUBROUTINE ExtendFactorization

END SUBMODULE IterateMethods

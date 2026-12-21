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

SUBMODULE(SymLanczos_Method) IterateMethods
USE ArnoldiBase_Method, ONLY: GetBNorm
USE ArnoldiBase_Method, ONLY: GetStartVector
USE ArnoldiBase_Method, ONLY: orthTol
USE ArnoldiBase_Method, ONLY: RequestProduct
USE ArnoldiBase_Method, ONLY: StartClock
USE ArnoldiBase_Method, ONLY: StopClock
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE F77_BLAS, ONLY: F77_DOT
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_SCAL
USE LapackAuxUtility, ONLY: F77_LASCL
USE RitzSortUtility, ONLY: SortRitz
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

! Runs the restart iterations. This is the ARPACK routine dsaup2.
SUBROUTINE RestartLoop(obj, task)
  TYPE(SymLanczos_), INTENT(INOUT) :: obj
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
      CALL ApplyShifts(kev=obj%kev, shifts=obj%shifts(1:obj%np), v=obj%v, &
                       h=obj%h, resid=obj%resid, q=obj%q, workd=obj%workd)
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
  TYPE(SymLanczos_), INTENT(INOUT) :: obj
  !! solver
  LOGICAL(LGT), INTENT(OUT) :: isDone
  !! true if the iteration has finished

  INTEGER(I4B) :: ierr, kev0, numZero

  isDone = .TRUE.
  CALL GetRitzValues(rnorm=obj%rnorm, h=obj%h, ritz=obj%ritz, &
                     bounds=obj%bounds, info=ierr)
  IF (ierr .NE. 0) THEN
    obj%info = -8
    RETURN
  END IF

  ! GetEigenPairs needs the original order
  obj%ritz0 = obj%ritz
  obj%bounds0 = obj%bounds

  obj%kev = obj%nev
  obj%np = obj%ncv - obj%nev
  CALL SortAndShift()
  obj%numConverged = GetNumConverged( &
                     ritz=obj%ritz(obj%np + 1:), &
                     bounds=obj%bounds(obj%np + 1:), tol=obj%tol)

  ! a Ritz value with a zero error bound is no useful shift
  numZero = COUNT(obj%bounds(1:obj%np) .EQ. 0.0_DFP)
  obj%np = obj%np - numZero
  obj%kev = obj%kev + numZero

  IF (obj%numConverged .GE. obj%nev .OR. obj%numIter .GT. obj%maxIter .OR. &
      obj%np .EQ. 0) THEN
    IF (obj%numIter .GT. obj%maxIter .AND. &
        obj%numConverged .LT. obj%kev) obj%info = 1
    IF (obj%np .EQ. 0 .AND. obj%numConverged .LT. obj%nev) obj%info = 3
    CALL SortFinal(obj)
    RETURN
  END IF
  isDone = .FALSE.

  IF (obj%numConverged .LT. obj%kev .AND. .NOT. obj%isUserShift) THEN
    ! keep more vectors as values converge, to avoid stagnation
    kev0 = obj%kev
    obj%kev = obj%kev + MIN(obj%numConverged, obj%np / 2)
    IF (obj%kev .EQ. 1 .AND. obj%ncv .GE. 6) THEN
      obj%kev = obj%ncv / 2
    ELSE IF (obj%kev .EQ. 1 .AND. obj%ncv .GT. 2) THEN
      obj%kev = 2
    END IF
    obj%np = obj%ncv - obj%kev
    IF (kev0 .LT. obj%kev) CALL SortAndShift()
  END IF

CONTAINS

SUBROUTINE SortAndShift()
  IF (obj%isUserShift) THEN
    CALL GetShifts(which=obj%which, kev=obj%kev, np=obj%np, &
                   ritz=obj%ritz, bounds=obj%bounds)
  ELSE
    CALL GetShifts(which=obj%which, kev=obj%kev, np=obj%np, &
                   ritz=obj%ritz, bounds=obj%bounds, shifts=obj%shifts)
  END IF
END SUBROUTINE SortAndShift
END SUBROUTINE SelectShifts

!----------------------------------------------------------------------------
!                                                                  SortFinal
!----------------------------------------------------------------------------

! Puts the converged Ritz values first
SUBROUTINE SortFinal(obj)
  TYPE(SymLanczos_), INTENT(INOUT) :: obj
  !! solver

  INTEGER(I4B) :: ii, half, upper, other, np
  REAL(DFP) :: temp, eps23
  REAL(DFP) :: scale(obj%nev)

  eps23 = (0.5_DFP * EPSILON(1.0_DFP))**(2.0_DFP / 3.0_DFP)

  ! wanted values first
  SELECT CASE (obj%which)
  CASE ("BE")
    CALL SortRitz("SA", obj%ritz, obj%bounds)
    half = obj%nev / 2
    upper = obj%nev - half
    IF (obj%kev .GT. 1) THEN
      np = obj%ncv - obj%nev
      DO ii = 1, MIN(half, np)
        other = MAX(obj%ncv - half, obj%ncv - np) + ii
        temp = obj%ritz(upper + ii)
        obj%ritz(upper + ii) = obj%ritz(other)
        obj%ritz(other) = temp
        temp = obj%bounds(upper + ii)
        obj%bounds(upper + ii) = obj%bounds(other)
        obj%bounds(other) = temp
      END DO
    END IF
  CASE ("LM")
    CALL SortRitz("SM", obj%ritz, obj%bounds)
  CASE ("SM")
    CALL SortRitz("LM", obj%ritz, obj%bounds)
  CASE ("LA")
    CALL SortRitz("SA", obj%ritz, obj%bounds)
  CASE ("SA")
    CALL SortRitz("LA", obj%ritz, obj%bounds)
  END SELECT

  ! among them, those with the smallest relative error first
  scale = MAX(eps23, ABS(obj%ritz(1:obj%nev)))
  obj%bounds(1:obj%nev) = obj%bounds(1:obj%nev) / scale
  CALL SortRitz("LA", obj%bounds(1:obj%nev), obj%ritz(1:obj%nev))
  scale = MAX(eps23, ABS(obj%ritz(1:obj%nev)))
  obj%bounds(1:obj%nev) = obj%bounds(1:obj%nev) * scale

  ! the converged values in the wanted order
  IF (obj%which .EQ. "BE") THEN
    CALL SortRitz("LA", obj%ritz(1:obj%numConverged), obj%bounds)
  ELSE
    CALL SortRitz(obj%which, obj%ritz(1:obj%numConverged), obj%bounds)
  END IF
END SUBROUTINE SortFinal

!----------------------------------------------------------------------------
!                                                        ExtendFactorization
!----------------------------------------------------------------------------

! Adds np vectors to a factorization with k vectors. This is the ARPACK
! routine dsaitr.
SUBROUTINE ExtendFactorization(obj, k, np, info, task)
  TYPE(SymLanczos_), INTENT(INOUT) :: obj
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
  REAL(DFP), PARAMETER :: safeMin = TINY(1.0_DFP)

  info = 0
  n = obj%n

  DO
    jj = obj%jj

    SELECT CASE (obj%extendStage)

    CASE (extendBegin)
      obj%jj = k + 1
      obj%isRestart = .FALSE.
      obj%extendStage = extendColumn

    CASE (extendColumn)
      obj%extendStage = extendNormalize
      IF (obj%rnorm .LE. 0.0_DFP) THEN
        ! The basis is an invariant subspace. Go on with a new random vector
        ! that is orthogonal to it.
        obj%numRestart = obj%numRestart + 1
        obj%numTry = 1
        obj%isRestart = .TRUE.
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
      ! mode 2 works with x^T A x, and needs no product with B here
      IF (obj%mode .NE. 2) THEN
        IF (obj%isGeneralized) THEN
          CALL RequestProduct(obj%ArnoldiBase_, opt%applyB, colR, colB, task)
          RETURN
        END IF
        obj%workd(:, colB) = obj%resid
      END IF

    CASE (extendProject)
      ! make the residual orthogonal to the basis
      IF (obj%mode .EQ. 2) THEN
        obj%wnorm = SQRT(ABS(F77_DOT(n, obj%resid, 1_I4B, &
                                     obj%workd(:, colV), 1_I4B)))
        CALL Orthogonalize(colV)
      ELSE
        obj%wnorm = GetBNorm(obj%isGeneralized, obj%resid, &
                             obj%workd(:, colB))
        CALL Orthogonalize(colB)
      END IF
      obj%h(jj, 2) = obj%workd(jj, colR)
      obj%h(jj, 1) = obj%rnorm
      IF (jj .EQ. 1 .OR. obj%isRestart) obj%h(jj, 1) = 0.0_DFP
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
      obj%isRestart = .FALSE.
      IF (obj%h(jj, 1) .LT. 0.0_DFP) THEN
        obj%h(jj, 1) = -obj%h(jj, 1)
        IF (jj .LT. k + np) THEN
          CALL F77_SCAL(n, -1.0_DFP, obj%v(:, jj + 1), 1_I4B)
        ELSE
          CALL F77_SCAL(n, -1.0_DFP, obj%resid, 1_I4B)
        END IF
      END IF
      obj%jj = jj + 1
      IF (obj%jj .GT. k + np) EXIT
      obj%extendStage = extendColumn

    END SELECT
  END DO

  obj%extendStage = extendBegin
  task = opt%done

CONTAINS

! resid = resid - V V^T workd(:, col), the coefficients go to column colR
SUBROUTINE Orthogonalize(col)
  INTEGER(I4B), INTENT(IN) :: col
  !! column of workd
  REAL(DFP) :: coeff(jj)
  CALL F77_GEMV("T", n, jj, 1.0_DFP, obj%v, n, obj%workd(:, col), 1_I4B, &
                0.0_DFP, coeff, 1_I4B)
  obj%workd(1:jj, colR) = coeff
  CALL F77_GEMV("N", n, jj, -1.0_DFP, obj%v, n, coeff, 1_I4B, 1.0_DFP, &
                obj%resid, 1_I4B)
END SUBROUTINE Orthogonalize

! One step of iterative refinement
SUBROUTINE Correct()
  CALL Orthogonalize(colB)
  IF (jj .EQ. 1 .OR. obj%isRestart) obj%h(jj, 1) = 0.0_DFP
  obj%h(jj, 2) = obj%h(jj, 2) + obj%workd(jj, colR)
  obj%extendStage = extendRefine
  CALL MultiplyByB(task)
END SUBROUTINE Correct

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

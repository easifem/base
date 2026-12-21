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
! summary: Implementation of the shared methods

SUBMODULE(ArnoldiBase_Method) Methods
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE F77_BLAS, ONLY: F77_DOT
USE F77_BLAS, ONLY: F77_GEMV
USE F77_BLAS, ONLY: F77_NRM2
USE LapackAuxUtility, ONLY: F77_LAPY2
USE LapackAuxUtility, ONLY: F77_LARNV
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: uniform = 2
!! random numbers between -1 and 1

! steps of GetStartVector
INTEGER(I4B), PARAMETER :: stageBegin = 0
INTEGER(I4B), PARAMETER :: stageInRange = 1
INTEGER(I4B), PARAMETER :: stageFirstNorm = 2
INTEGER(I4B), PARAMETER :: stageNorm = 3

CONTAINS

!----------------------------------------------------------------------------
!                                                             GetStartVector
!----------------------------------------------------------------------------

MODULE PROCEDURE GetStartVector1
INTEGER(I4B), PARAMETER :: maxPass = 5
!! largest number of extra orthogonalizations

info = 0

DO
  SELECT CASE (obj%startStage)

  CASE (stageBegin)
    obj%startPass = 0
    IF (.NOT. isGiven) THEN
      CALL F77_LARNV(uniform, obj%seed, SIZE(resid, kind=I4B), resid)
    END IF
    obj%startStage = stageInRange
    IF (numTry .EQ. 1) THEN
      workd(:, 1) = resid
      CALL RequestProduct(obj, opt%applyOpInit, 1_I4B, 2_I4B, task)
      RETURN
    END IF

  CASE (stageInRange)
    IF (numTry .EQ. 1) resid = workd(:, 2)
    obj%startStage = stageFirstNorm
    CALL MultiplyByB(task)
    IF (task .EQ. opt%applyB) RETURN

  CASE (stageFirstNorm)
    obj%startNorm = GetBNorm(obj%isGeneralized, resid, workd(:, 1))
    obj%rnorm = obj%startNorm
    IF (j .EQ. 1) EXIT
    CALL Orthogonalize()
    obj%startStage = stageNorm
    CALL MultiplyByB(task)
    IF (task .EQ. opt%applyB) RETURN

  CASE (stageNorm)
    obj%rnorm = GetBNorm(obj%isGeneralized, resid, workd(:, 1))
    IF (obj%rnorm .GT. orthTol * obj%startNorm) EXIT

    obj%startPass = obj%startPass + 1
    IF (obj%startPass .GT. maxPass) THEN
      ! the vector lies in the span of the basis
      resid = 0.0_DFP
      obj%rnorm = 0.0_DFP
      info = -1
      EXIT
    END IF
    obj%startNorm = obj%rnorm
    CALL Orthogonalize()
    CALL MultiplyByB(task)
    IF (task .EQ. opt%applyB) RETURN

  END SELECT
END DO

obj%startStage = stageBegin
task = opt%done

CONTAINS

! resid = resid - V V^T B resid, for the first j - 1 columns
SUBROUTINE Orthogonalize()
  INTEGER(I4B) :: n
  n = SIZE(resid, kind=I4B)
  CALL F77_GEMV("T", n, j - 1, 1.0_DFP, v, n, workd(:, 1), 1_I4B, 0.0_DFP, &
                workd(:, 2), 1_I4B)
  CALL F77_GEMV("N", n, j - 1, -1.0_DFP, v, n, workd(:, 2), 1_I4B, 1.0_DFP, &
                resid, 1_I4B)
END SUBROUTINE Orthogonalize

! First column of workd = B * resid
SUBROUTINE MultiplyByB(newTask)
  INTEGER(I4B), INTENT(OUT) :: newTask
  !! `applyB` if the caller has to do it
  newTask = opt%start
  IF (obj%isGeneralized) THEN
    workd(:, 2) = resid
    CALL RequestProduct(obj, opt%applyB, 2_I4B, 1_I4B, newTask)
  ELSE
    workd(:, 1) = resid
  END IF
END SUBROUTINE MultiplyByB
END PROCEDURE GetStartVector1

!----------------------------------------------------------------------------
!                                                             GetStartVector
!----------------------------------------------------------------------------

MODULE PROCEDURE GetStartVector2
INTEGER(I4B), PARAMETER :: maxPass = 1
!! largest number of extra orthogonalizations
COMPLEX(DFPC), PARAMETER :: one = (1.0_DFP, 0.0_DFP)
COMPLEX(DFPC), PARAMETER :: zero = (0.0_DFP, 0.0_DFP)

info = 0

DO
  SELECT CASE (obj%startStage)

  CASE (stageBegin)
    obj%startPass = 0
    IF (.NOT. isGiven) THEN
      CALL F77_LARNV(uniform, obj%seed, SIZE(resid, kind=I4B), resid)
    END IF
    obj%startStage = stageInRange
    IF (numTry .EQ. 1) THEN
      workd(:, 1) = resid
      CALL RequestProduct(obj, opt%applyOpInit, 1_I4B, 2_I4B, task)
      RETURN
    END IF

  CASE (stageInRange)
    IF (numTry .EQ. 1) resid = workd(:, 2)
    obj%startStage = stageFirstNorm
    CALL MultiplyByB(task)
    IF (task .EQ. opt%applyB) RETURN

  CASE (stageFirstNorm)
    obj%startNorm = GetBNorm(obj%isGeneralized, resid, workd(:, 1))
    obj%rnorm = obj%startNorm
    IF (j .EQ. 1) EXIT
    CALL Orthogonalize()
    obj%startStage = stageNorm
    CALL MultiplyByB(task)
    IF (task .EQ. opt%applyB) RETURN

  CASE (stageNorm)
    obj%rnorm = GetBNorm(obj%isGeneralized, resid, workd(:, 1))
    IF (obj%rnorm .GT. orthTol * obj%startNorm) EXIT

    obj%startPass = obj%startPass + 1
    IF (obj%startPass .GT. maxPass) THEN
      ! the vector lies in the span of the basis
      resid = zero
      obj%rnorm = 0.0_DFP
      info = -1
      EXIT
    END IF
    obj%startNorm = obj%rnorm
    CALL Orthogonalize()
    CALL MultiplyByB(task)
    IF (task .EQ. opt%applyB) RETURN

  END SELECT
END DO

obj%startStage = stageBegin
task = opt%done

CONTAINS

! resid = resid - V V^T B resid, for the first j - 1 columns
SUBROUTINE Orthogonalize()
  INTEGER(I4B) :: n
  n = SIZE(resid, kind=I4B)
  CALL F77_GEMV("C", n, j - 1, one, v, n, workd(:, 1), 1_I4B, zero, &
                workd(:, 2), 1_I4B)
  CALL F77_GEMV("N", n, j - 1, -one, v, n, workd(:, 2), 1_I4B, one, &
                resid, 1_I4B)
END SUBROUTINE Orthogonalize

! First column of workd = B * resid
SUBROUTINE MultiplyByB(newTask)
  INTEGER(I4B), INTENT(OUT) :: newTask
  !! `applyB` if the caller has to do it
  newTask = opt%start
  IF (obj%isGeneralized) THEN
    workd(:, 2) = resid
    CALL RequestProduct(obj, opt%applyB, 2_I4B, 1_I4B, newTask)
  ELSE
    workd(:, 1) = resid
  END IF
END SUBROUTINE MultiplyByB
END PROCEDURE GetStartVector2

!----------------------------------------------------------------------------
!                                                                   GetBNorm
!----------------------------------------------------------------------------

MODULE PROCEDURE GetBNorm1
INTEGER(I4B) :: n
n = SIZE(x, kind=I4B)
IF (isGeneralized) THEN
  ans = SQRT(ABS(F77_DOT(n, x, 1_I4B, bx, 1_I4B)))
ELSE
  ans = F77_NRM2(n, x, 1_I4B)
END IF
END PROCEDURE GetBNorm1

!----------------------------------------------------------------------------
!                                                                   GetBNorm
!----------------------------------------------------------------------------

MODULE PROCEDURE GetBNorm2
COMPLEX(DFPC) :: temp
IF (isGeneralized) THEN
  ! BLAS libraries disagree on how to return a complex number, so the
  ! intrinsic function is used here
  temp = DOT_PRODUCT(x, bx)
  ans = SQRT(F77_LAPY2(REAL(temp, DFP), AIMAG(temp)))
ELSE
  ans = F77_NRM2(SIZE(x, kind=I4B), x, 1_I4B)
END IF
END PROCEDURE GetBNorm2

!----------------------------------------------------------------------------
!                                                             RequestProduct
!----------------------------------------------------------------------------

MODULE PROCEDURE RequestProduct
obj%ix = ix
obj%iy = iy
newTask = task
IF (task .EQ. opt%applyB) THEN
  obj%numB = obj%numB + 1
ELSE
  obj%numOp = obj%numOp + 1
END IF
END PROCEDURE RequestProduct

!----------------------------------------------------------------------------
!                                                                 StartClock
!----------------------------------------------------------------------------

MODULE PROCEDURE StartClock
obj%task = task
CALL CPU_TIME(obj%clockTask)
IF (task .EQ. opt%done) obj%timeTotal = obj%clockTask - obj%clockStart
END PROCEDURE StartClock

!----------------------------------------------------------------------------
!                                                                  StopClock
!----------------------------------------------------------------------------

MODULE PROCEDURE StopClock
REAL(DFP) :: now
CALL CPU_TIME(now)
SELECT CASE (obj%task)
CASE (opt%start)
  obj%clockStart = now
CASE (opt%applyOp, opt%applyOpInit)
  obj%timeOp = obj%timeOp + now - obj%clockTask
CASE (opt%applyB)
  obj%timeB = obj%timeB + now - obj%clockTask
END SELECT
END PROCEDURE StopClock

END SUBMODULE Methods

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
! summary: Implementation of the solve loop

SUBMODULE(ArnoldiSolve_Method) Methods
USE Arnoldi_Method, ONLY: Iterate
USE ArnoldiTypes, ONLY: ArnoldiBase_
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ComplexArnoldi_Method, ONLY: Iterate
USE SymLanczos_Method, ONLY: Iterate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Solve1
INTEGER(I4B) :: task

CALL CheckProcedures(obj%ArnoldiBase_, PRESENT(applyA), PRESENT(solveOp), &
                     PRESENT(applyB))
IF (obj%info .LT. 0) RETURN

DO
  CALL Iterate(obj, task)
  IF (task .EQ. opt%done) EXIT
  CALL RunRealTask(obj%ArnoldiBase_, task, .TRUE., obj%workd, applyA, &
               solveOp, applyB)
END DO
END PROCEDURE obj_Solve1

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Solve2
INTEGER(I4B) :: task

CALL CheckProcedures(obj%ArnoldiBase_, PRESENT(applyA), PRESENT(solveOp), &
                     PRESENT(applyB))
IF (obj%info .LT. 0) RETURN

DO
  CALL Iterate(obj, task)
  IF (task .EQ. opt%done) EXIT
  CALL RunRealTask(obj%ArnoldiBase_, task, .FALSE., obj%workd, applyA, &
               solveOp, applyB)
END DO
END PROCEDURE obj_Solve2

!----------------------------------------------------------------------------
!                                                                      Solve
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Solve3
INTEGER(I4B) :: task

CALL CheckProcedures(obj%ArnoldiBase_, PRESENT(applyA), PRESENT(solveOp), &
                     PRESENT(applyB))
IF (obj%info .LT. 0) RETURN

DO
  CALL Iterate(obj, task)
  IF (task .EQ. opt%done) EXIT
  CALL RunComplexTask(obj%ArnoldiBase_, task, obj%workd, applyA, &
               solveOp, applyB)
END DO
END PROCEDURE obj_Solve3

!----------------------------------------------------------------------------
!                                                            CheckProcedures
!----------------------------------------------------------------------------

! Sets obj%info if the mode needs a procedure that is not present
PURE SUBROUTINE CheckProcedures(obj, isApplyA, isSolveOp, isApplyB)
  TYPE(ArnoldiBase_), INTENT(INOUT) :: obj
  !! common part of the solver
  LOGICAL(LGT), INTENT(IN) :: isApplyA
  !! true if applyA is present
  LOGICAL(LGT), INTENT(IN) :: isSolveOp
  !! true if solveOp is present
  LOGICAL(LGT), INTENT(IN) :: isApplyB
  !! true if applyB is present

  LOGICAL(LGT) :: isNeedA

  IF (obj%info .LT. 0) RETURN
  isNeedA = obj%mode .EQ. 1 .OR. obj%mode .EQ. 2 .OR. obj%mode .EQ. 5
  IF ((isNeedA .AND. .NOT. isApplyA) .OR. &
      (obj%mode .NE. 1 .AND. .NOT. isSolveOp) .OR. &
      (obj%isGeneralized .AND. .NOT. isApplyB)) THEN
    obj%info = -20
  ELSE IF (obj%isUserShift) THEN
    obj%info = -21
  END IF
END SUBROUTINE CheckProcedures

!----------------------------------------------------------------------------
!                                                                RunRealTask
!----------------------------------------------------------------------------

! Does one task of the solver
SUBROUTINE RunRealTask(obj, task, isSymmetric, workd, applyA, solveOp, applyB)
  TYPE(ArnoldiBase_), INTENT(IN) :: obj
  !! common part of the solver
  INTEGER(I4B), INTENT(IN) :: task
  !! what the solver needs
  LOGICAL(LGT), INTENT(IN) :: isSymmetric
  !! true for the symmetric solver
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: workd(:, :)
  !! work columns of the solver
  PROCEDURE(RealOperator), OPTIONAL :: applyA
  !! multiplies by A
  PROCEDURE(RealOperator), OPTIONAL :: solveOp
  !! solves a linear system
  PROCEDURE(RealOperator), OPTIONAL :: applyB
  !! multiplies by B

  REAL(DFP) :: temp(SIZE(workd, 1))

  IF (task .EQ. opt%applyB) THEN
    CALL applyB(workd(:, obj%ix), workd(:, obj%iy))
    RETURN
  END IF

  SELECT CASE (obj%mode)
  CASE (1)
    CALL applyA(workd(:, obj%ix), workd(:, obj%iy))

  CASE (2, 5)
    CALL applyA(workd(:, obj%ix), temp)
    ! the symmetric solver needs A x in mode 2
    IF (isSymmetric .AND. obj%mode .EQ. 2) workd(:, obj%ix) = temp
    CALL solveOp(temp, workd(:, obj%iy))

  CASE DEFAULT
    IF (task .EQ. opt%applyOp) THEN
      ! B x is already known
      temp = workd(:, obj%ibx)
    ELSE IF (obj%isGeneralized) THEN
      CALL applyB(workd(:, obj%ix), temp)
    ELSE
      temp = workd(:, obj%ix)
    END IF
    CALL solveOp(temp, workd(:, obj%iy))
  END SELECT
END SUBROUTINE RunRealTask

!----------------------------------------------------------------------------
!                                                             RunComplexTask
!----------------------------------------------------------------------------

! Does one task of the solver
SUBROUTINE RunComplexTask(obj, task, workd, applyA, solveOp, applyB)
  TYPE(ArnoldiBase_), INTENT(IN) :: obj
  !! common part of the solver
  INTEGER(I4B), INTENT(IN) :: task
  !! what the solver needs
  COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: workd(:, :)
  !! work columns of the solver
  PROCEDURE(ComplexOperator), OPTIONAL :: applyA
  !! multiplies by A
  PROCEDURE(ComplexOperator), OPTIONAL :: solveOp
  !! solves a linear system
  PROCEDURE(ComplexOperator), OPTIONAL :: applyB
  !! multiplies by B

  COMPLEX(DFPC) :: temp(SIZE(workd, 1))

  IF (task .EQ. opt%applyB) THEN
    CALL applyB(workd(:, obj%ix), workd(:, obj%iy))
    RETURN
  END IF

  SELECT CASE (obj%mode)
  CASE (1)
    CALL applyA(workd(:, obj%ix), workd(:, obj%iy))

  CASE (2)
    CALL applyA(workd(:, obj%ix), temp)
    CALL solveOp(temp, workd(:, obj%iy))

  CASE DEFAULT
    IF (task .EQ. opt%applyOp) THEN
      ! B x is already known
      temp = workd(:, obj%ibx)
    ELSE IF (obj%isGeneralized) THEN
      CALL applyB(workd(:, obj%ix), temp)
    ELSE
      temp = workd(:, obj%ix)
    END IF
    CALL solveOp(temp, workd(:, obj%iy))
  END SELECT
END SUBROUTINE RunComplexTask

END SUBMODULE Methods

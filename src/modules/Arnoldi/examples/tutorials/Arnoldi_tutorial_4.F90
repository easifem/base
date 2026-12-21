!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write the loop around the solver yourself
!
! Solve of tutorial 1 hides a loop. This tutorial writes the loop, for the
! same matrix. It is useful if the product does not fit in a procedure with
! two arguments, or if the program has to do something between two steps.
!
! Iterate runs until it needs something, and returns a task. The program does
! the task and calls Iterate again. This is called reverse communication.
!
! The vectors are columns of the array workd of the solver: column ix has the
! input, and column iy is for the result.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: SymLanczos_
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE SymLanczos_Method, ONLY: Iterate
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 100 ! size of the matrix
INTEGER(I4B), PARAMETER :: nev = 4 ! number of wanted eigenvalues
TYPE(SymLanczos_) :: solver, large, small
REAL(DFP) :: d(nev)
INTEGER(I4B) :: info, task, taskLarge, taskSmall

CALL Display("## Step 1: the loop")

CALL Initiate(solver, n, nev, which="LA")
DO
  CALL Iterate(solver, task)
  SELECT CASE (task)
  CASE (opt%done)
    EXIT
  CASE (opt%applyOpInit, opt%applyOp)
    ! Compute y = A x. Mode 1 asks for nothing else. The modes with a second
    ! matrix also have the task applyB.
    CALL ApplyA(solver%workd(:, solver%ix), solver%workd(:, solver%iy))
  END SELECT
END DO
CALL Display(val=solver%info, msg="info = ")
CALL Display(val=solver%numIter, msg="restart iterations = ")
CALL GetEigenPairs(solver, d, info=info)
CALL Display(val=d, msg="largest eigenvalues", orient="row", full=.TRUE.)

CALL Display("## Step 2: two solves at the same time")

! Each solver has its own state, so their steps can alternate. If a solver is
! done, do not call it again.
CALL Initiate(large, n, nev, which="LA")
CALL Initiate(small, n, nev, which="SA", maxIter=1000_I4B)
taskLarge = opt%start
taskSmall = opt%start
DO WHILE (taskLarge .NE. opt%done .OR. taskSmall .NE. opt%done)
  IF (taskLarge .NE. opt%done) CALL DoStep(large, taskLarge)
  IF (taskSmall .NE. opt%done) CALL DoStep(small, taskSmall)
END DO
CALL GetEigenPairs(large, d, info=info)
CALL Display(val=d, msg="largest eigenvalues", orient="row", full=.TRUE.)
CALL GetEigenPairs(small, d, info=info)
CALL Display(val=d, msg="smallest eigenvalues", orient="row", full=.TRUE.)

CONTAINS

! Run a solver to its next task, and do the task
SUBROUTINE DoStep(obj, task)
  TYPE(SymLanczos_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(OUT) :: task
  CALL Iterate(obj, task)
  IF (task .EQ. opt%done) RETURN
  CALL ApplyA(obj%workd(:, obj%ix), obj%workd(:, obj%iy))
END SUBROUTINE DoStep

! y = A x. x and y are different columns of workd.
SUBROUTINE ApplyA(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = 2.0_DFP * x
  y(2:n) = y(2:n) - x(1:n - 1)
  y(1:n - 1) = y(1:n - 1) - x(2:n)
END SUBROUTINE ApplyA

END PROGRAM main

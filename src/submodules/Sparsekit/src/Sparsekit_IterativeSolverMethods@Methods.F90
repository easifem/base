! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Kesheng John Wu
! date: 1993
! summary: Iterative solvers with reverse communication
!
! The interfaces in `Sparsekit_IterativeSolverMethods.F90` document
! each routine.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Moved to a submodule of `Sparsekit_IterativeSolverMethods`

SUBMODULE(Sparsekit_IterativeSolverMethods) Methods
USE F95_BLAS, ONLY: DOT
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                          CG
!----------------------------------------------------------------------------

MODULE PROCEDURE CG
INTEGER(I4B) :: i
REAL(DFP) :: alpha
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp

! work space:
! w(:,1) -- residual vector
! w(:,2) -- P, the conjugate direction
! w(:,3) -- A P, matrix multiply the conjugate direction
! w(:,4) -- temporary storage for results of preconditioning
! w(:,5) -- change in the solution (sol) is stored here until
!   termination of this solver

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared

IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  alpha = saved_state%reals(1)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%reals(1) = alpha
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
END SUBROUTINE store
SUBROUTINE run(w)
  ! the work array, as 5 vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, 5)
  INTEGER(I4B) :: control_state
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 2
        CYCLE control_flow
      CASE (2)
        control_state = 3
        CYCLE control_flow
      CASE (3)
        control_state = 5
        CYCLE control_flow
      CASE (4)
        control_state = 6
        CYCLE control_flow
      CASE (5)
        control_state = 7
        CYCLE control_flow
      CASE (6)
        control_state = 8
        CYCLE control_flow
      CASE (7)
        control_state = 10
        CYCLE control_flow
      END SELECT
      ! initialization
      CALL InitiateSolver(ipar, fpar, 5*n, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      ! request for matrix vector multiplication A*x in the initialization
      ipar(1) = 1
      ipar(8) = n + 1
      ipar(9) = ipar(8) + n
      ipar(10) = 1
      DO i = 1, n
        w(i, 2) = sol(i)
      END DO
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = 1
      DO i = 1, n
        w(i, 2) = rhs(i) - w(i, 3)
      END DO
      fpar(11) = fpar(11) + n
      ! if left preconditioned
      IF (lp) THEN
        ipar(1) = 3
        ipar(9) = 1
        ipar(10) = 2
        RETURN
      END IF
      control_state = 3
      CYCLE control_flow
    CASE (3)
      IF (lp) THEN
        DO i = 1, n
          w(i, 2) = w(i, 1)
        END DO
      ELSE
        DO i = 1, n
          w(i, 1) = w(i, 2)
        END DO
      END IF
      fpar(7) = DotProduct(n, w(:, 1), w(:, 1))
      fpar(11) = fpar(11) + 2*n
      fpar(3) = SQRT(fpar(7))
      fpar(5) = fpar(3)
      IF (ABS(ipar(3)) .EQ. 2) THEN
        fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
        fpar(11) = fpar(11) + 2*n
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(4) = fpar(1)*fpar(3) + fpar(2)
      END IF
      IF (fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
        ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))) THEN
        fpar(6) = fpar(5)
        control_state = 9
        CYCLE control_flow
      END IF
      ! before iteration can continue, we need to compute A * p, which
      ! includes the preconditioning operations
      control_state = 4
      CYCLE control_flow
    CASE (4)
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = n + 1
        IF (lp) THEN
          ipar(9) = ipar(8) + n
        ELSE
          ipar(9) = 3*n + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 3*n + 1
      ELSE
        ipar(9) = n + n + 1
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = n + n + 1
        ipar(10) = 5
        RETURN
      END IF
      ! continuing with the iterations
      control_state = 7
      CYCLE control_flow
    CASE (7)
      ipar(7) = ipar(7) + 1
      alpha = DotProduct(n, w(:, 2), w(:, 3))
      fpar(11) = fpar(11) + 2*n
      IF (IsBreakdown(alpha, ipar)) THEN
        control_state = 9
        CYCLE control_flow
      END IF
      alpha = fpar(7)/alpha
      DO i = 1, n
        w(i, 5) = w(i, 5) + alpha*w(i, 2)
        w(i, 1) = w(i, 1) - alpha*w(i, 3)
      END DO
      fpar(11) = fpar(11) + 4*n
      ! are we ready to terminate ?
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = 4*n + 1
        ipar(9) = 3*n + 1
        ipar(10) = 6
        RETURN
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      IF (ipar(3) .EQ. 999) THEN
        IF (ipar(11) .EQ. 1) THEN
          control_state = 9
          CYCLE control_flow
        ELSE IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
          ipar(1) = -1
          control_state = 9
          CYCLE control_flow
        END IF
        ! IsConverged does this for the other tests
        fpar(5) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
        fpar(11) = fpar(11) + 2*n
      ELSE IF (IsConverged(n, ipar, 1, fpar, w, w(1, 2), alpha)) THEN
        control_state = 9
        CYCLE control_flow
      END IF
      ! continue the iterations
      alpha = fpar(5)*fpar(5)/fpar(7)
      fpar(7) = fpar(5)*fpar(5)
      DO i = 1, n
        w(i, 2) = w(i, 1) + alpha*w(i, 2)
      END DO
      fpar(11) = fpar(11) + 2*n
      control_state = 4
      CYCLE control_flow
    CASE (9)
      IF (rp) THEN
        IF (ipar(1) .LT. 0) ipar(12) = ipar(1)
        ipar(1) = 5
        ipar(8) = 4*n + 1
        ipar(9) = ipar(8) - n
        ipar(10) = 7
        RETURN
      END IF
      control_state = 10
      CYCLE control_flow
    CASE (10)
      IF (rp) THEN
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
      ELSE
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 5))
      END IF
      RETURN
    CASE (11)
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE CG

!----------------------------------------------------------------------------
!                                                                         PCG
!----------------------------------------------------------------------------

MODULE PROCEDURE PCG
REAL(DFP) :: alpha
REAL(DFP) :: rho

! work space:
! w(:,1) -- residual vector r
! w(:,2) -- p, the conjugate direction
! w(:,3) -- A p
! w(:,4) -- z = M^{-1} r
! w(:,5) -- change in the solution

TYPE(SolverState_), SAVE :: shared

IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF

CONTAINS

SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  alpha = saved_state%reals(1)
  rho = saved_state%reals(2)
END SUBROUTINE load

SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%reals(1) = alpha
  saved_state%reals(2) = rho
END SUBROUTINE store

! ipar(10) is the step that needs the answer of the caller
SUBROUTINE run(w)
  ! the work array, as 5 vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, 5)
  LOGICAL(LGT) :: lp, rp, isdone
  INTEGER(I4B) :: step

  step = ipar(10)
  IF (ipar(1) .LE. 0) step = 0

  SELECT CASE (step)
  CASE (0)
    ! ask for A sol
    CALL InitiateSolver(ipar, fpar, 5*n, 1, lp, rp, w)
    IF (ipar(1) .LT. 0) RETURN
    w(:, 2) = sol
    CALL AskProduct(1_I4B)

  CASE (1)
    ! initial residual
    ipar(7) = ipar(7) + 1
    ipar(13) = 1
    w(:, 1) = rhs - w(:, 3)
    fpar(3) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
    fpar(5) = fpar(3)
    fpar(11) = fpar(11) + 3*n
    IF (ABS(ipar(3)) .EQ. 2) THEN
      fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
      fpar(11) = fpar(11) + 2*n
    ELSE IF (ipar(3) .NE. 999) THEN
      fpar(4) = fpar(1)*fpar(3) + fpar(2)
    END IF

    isdone = fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
      ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))
    IF (isdone) THEN
      fpar(6) = fpar(5)
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 5))
      RETURN
    END IF
    CALL AskPreconditioner(w)

  CASE (2)
    ! z = M^{-1} r is ready
    CALL SetDirection(w)

  CASE (3)
    ! A p is ready
    ipar(7) = ipar(7) + 1
    alpha = DotProduct(n, w(:, 2), w(:, 3))
    fpar(11) = fpar(11) + 2*n
    IF (IsBreakdown(alpha, ipar)) THEN
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 5))
      RETURN
    END IF
    alpha = rho/alpha
    w(:, 5) = w(:, 5) + alpha*w(:, 2)
    w(:, 1) = w(:, 1) - alpha*w(:, 3)
    fpar(11) = fpar(11) + 4*n

    IF (ipar(3) .EQ. 999) THEN
      ! the caller does the convergence test
      ipar(1) = 10
      ipar(8) = 4*n + 1
      ipar(9) = 3*n + 1
      ipar(10) = 4
      RETURN
    END IF

    IF (IsConverged(n, ipar, 1, fpar, w(1, 1), w(1, 2), alpha)) THEN
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 5))
      RETURN
    END IF
    CALL AskPreconditioner(w)

  CASE DEFAULT
    ! the caller did the convergence test
    isdone = ipar(11) .EQ. 1
    IF (.NOT. isdone .AND. ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
      ipar(1) = -1
      isdone = .TRUE.
    END IF
    IF (isdone) THEN
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 5))
      RETURN
    END IF
    fpar(5) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
    fpar(11) = fpar(11) + 2*n
    CALL AskPreconditioner(w)
  END SELECT
END SUBROUTINE run

! ask for w(:, 3) = A w(:, 2)
SUBROUTINE AskProduct(next)
  INTEGER(I4B), INTENT(IN) :: next
  ipar(1) = 1
  ipar(8) = n + 1
  ipar(9) = 2*n + 1
  ipar(10) = next
END SUBROUTINE AskProduct

! ask for w(:, 4) = M^{-1} w(:, 1). Without a preconditioner, continue
SUBROUTINE AskPreconditioner(w)
  REAL(DFP), INTENT(INOUT) :: w(n, 5)

  IF (ipar(2) .EQ. 0) THEN
    w(:, 4) = w(:, 1)
    CALL SetDirection(w)
    RETURN
  END IF
  ipar(1) = 3
  ipar(8) = 1
  ipar(9) = 3*n + 1
  ipar(10) = 2
END SUBROUTINE AskPreconditioner

! compute the next direction p from z, and ask for A p
SUBROUTINE SetDirection(w)
  REAL(DFP), INTENT(INOUT) :: w(n, 5)
  REAL(DFP) :: beta, rho0
  LOGICAL(LGT) :: isbad, isfirst

  isfirst = ipar(7) .EQ. ipar(13)
  rho0 = rho
  rho = DotProduct(n, w(:, 1), w(:, 4))
  fpar(11) = fpar(11) + 2*n

  isbad = IsBreakdown(rho, ipar)
  IF (.NOT. isbad .AND. rho .LT. 0.0_DFP) THEN
    ! M is not positive definite
    ipar(1) = -3
    isbad = .TRUE.
  END IF
  IF (isbad) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 5))
    RETURN
  END IF

  beta = 0.0_DFP
  IF (.NOT. isfirst) beta = rho/rho0
  w(:, 2) = w(:, 4) + beta*w(:, 2)
  fpar(11) = fpar(11) + 2*n
  CALL AskProduct(3_I4B)
END SUBROUTINE SetDirection
END PROCEDURE PCG

!----------------------------------------------------------------------------
!                                                                     MINRES
!----------------------------------------------------------------------------

MODULE PROCEDURE MINRES
! coefficients of the Lanczos method and of the Givens rotations
REAL(DFP) :: gamma, gamma0, delta, eta, c, c0, s, s0
! 1 or 2, the current vector of the three pairs of vectors
INTEGER(I4B) :: icur

! work space:
! w(:,1) -- residual vector r
! w(:,2) -- A z
! w(:,3:4) -- Lanczos vectors v, the current and the other one
! w(:,5:6) -- z = M^{-1} v, the current and the other one
! w(:,7:8) -- directions, the last two
! w(:,9) -- change in the solution

TYPE(SolverState_), SAVE :: shared

IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF

CONTAINS

SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  icur = saved_state%ints(1)
  gamma = saved_state%reals(1)
  gamma0 = saved_state%reals(2)
  delta = saved_state%reals(3)
  eta = saved_state%reals(4)
  c = saved_state%reals(5)
  c0 = saved_state%reals(6)
  s = saved_state%reals(7)
  s0 = saved_state%reals(8)
END SUBROUTINE load

SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = icur
  saved_state%reals(1:8) = [gamma, gamma0, delta, eta, c, c0, s, s0]
END SUBROUTINE store

! ipar(10) is the step that needs the answer of the caller
SUBROUTINE run(w)
  ! the work array, as 9 vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, 9)
  LOGICAL(LGT) :: lp, rp, isdone
  INTEGER(I4B) :: step, iv, iv0, iz

  step = ipar(10)
  IF (ipar(1) .LE. 0) step = 0

  SELECT CASE (step)
  CASE (0)
    ! ask for A sol
    CALL InitiateSolver(ipar, fpar, 9*n, 1, lp, rp, w)
    IF (ipar(1) .LT. 0) RETURN
    icur = 1
    w(:, 5) = sol
    CALL AskProduct(1_I4B)

  CASE (1)
    ! initial residual
    ipar(7) = ipar(7) + 1
    ipar(13) = 1
    w(:, 1) = rhs - w(:, 2)
    fpar(3) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
    fpar(5) = fpar(3)
    fpar(11) = fpar(11) + 3*n
    IF (ABS(ipar(3)) .EQ. 2) THEN
      fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
      fpar(11) = fpar(11) + 2*n
    ELSE IF (ipar(3) .NE. 999) THEN
      fpar(4) = fpar(1)*fpar(3) + fpar(2)
    END IF

    isdone = fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
      ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))
    IF (isdone) THEN
      fpar(6) = fpar(5)
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
      RETURN
    END IF
    w(:, 3) = w(:, 1)
    CALL AskPreconditioner(w, 2_I4B)
    ! without a preconditioner, z is ready
    IF (ipar(1) .EQ. 1) CALL StartLanczos(w)

  CASE (2)
    CALL StartLanczos(w)

  CASE (3)
    ! A z is ready, compute the next v
    iv = 2 + icur
    iv0 = 5 - icur
    iz = 4 + icur
    ipar(7) = ipar(7) + 1
    delta = DotProduct(n, w(:, iz), w(:, 2))
    w(:, iv0) = w(:, 2) - (delta/gamma)*w(:, iv) - (gamma/gamma0)*w(:, iv0)
    fpar(11) = fpar(11) + 6*n
    icur = 3 - icur
    CALL AskPreconditioner(w, 4_I4B)
    IF (ipar(1) .EQ. 1) CALL UpdateSolution(w)

  CASE (4)
    CALL UpdateSolution(w)

  CASE DEFAULT
    ! the caller did the convergence test
    isdone = ipar(11) .EQ. 1
    IF (.NOT. isdone .AND. ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
      ipar(1) = -1
      isdone = .TRUE.
    END IF
    IF (isdone) THEN
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
      RETURN
    END IF
    fpar(5) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
    fpar(11) = fpar(11) + 2*n
    CALL NextProduct(w)
  END SELECT
END SUBROUTINE run

! ask for w(:, 2) = A z, with the current z
SUBROUTINE AskProduct(next)
  INTEGER(I4B), INTENT(IN) :: next
  ipar(1) = 1
  ipar(8) = (3 + icur)*n + 1
  ipar(9) = n + 1
  ipar(10) = next
END SUBROUTINE AskProduct

! ask for the current z = M^{-1} v. Without a preconditioner, copy v and set
! ipar(1) to 1
SUBROUTINE AskPreconditioner(w, next)
  REAL(DFP), INTENT(INOUT) :: w(n, 9)
  INTEGER(I4B), INTENT(IN) :: next

  IF (ipar(2) .EQ. 0) THEN
    w(:, 4 + icur) = w(:, 2 + icur)
    ipar(1) = 1
    RETURN
  END IF
  ipar(1) = 3
  ipar(8) = (1 + icur)*n + 1
  ipar(9) = (3 + icur)*n + 1
  ipar(10) = next
END SUBROUTINE AskPreconditioner

! the first z is ready
SUBROUTINE StartLanczos(w)
  REAL(DFP), INTENT(INOUT) :: w(n, 9)

  c = 1.0_DFP
  c0 = 1.0_DFP
  s = 0.0_DFP
  s0 = 0.0_DFP
  gamma0 = 1.0_DFP
  gamma = GetGamma(w)
  IF (ipar(1) .LT. 0) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
    RETURN
  END IF
  eta = gamma
  CALL NextProduct(w)
END SUBROUTINE StartLanczos

! norm of the current v, SQRT(z v). ipar(1) is negative if it is not valid
FUNCTION GetGamma(w) RESULT(ans)
  REAL(DFP), INTENT(IN) :: w(n, 9)
  REAL(DFP) :: ans

  ans = DotProduct(n, w(:, 2 + icur), w(:, 4 + icur))
  fpar(11) = fpar(11) + 2*n
  IF (ans .GE. 0.0_DFP) THEN
    ans = SQRT(ans)
  ELSE IF (ans .LT. 0.0_DFP) THEN
    ! M is not positive definite
    ipar(1) = -3
  ELSE
    ipar(1) = -9
  END IF
END FUNCTION GetGamma

! scale the current z, and ask for A z
SUBROUTINE NextProduct(w)
  REAL(DFP), INTENT(INOUT) :: w(n, 9)

  IF (IsBreakdown(gamma, ipar)) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
    RETURN
  END IF
  w(:, 4 + icur) = w(:, 4 + icur)/gamma
  fpar(11) = fpar(11) + n
  CALL AskProduct(3_I4B)
END SUBROUTINE NextProduct

! the next z is ready. Update the rotations, the solution and the residual
SUBROUTINE UpdateSolution(w)
  REAL(DFP), INTENT(INOUT) :: w(n, 9)
  REAL(DFP) :: alpha0, alpha1, alpha2, alpha3, step
  INTEGER(I4B) :: iv, iz, id, id0

  ! v is the new vector, and z is the one before it
  iv = 2 + icur
  iz = 7 - icur
  id = 6 + icur
  id0 = 9 - icur

  gamma0 = gamma
  gamma = GetGamma(w)
  IF (ipar(1) .LT. 0) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
    RETURN
  END IF

  alpha0 = c*delta - c0*s*gamma0
  alpha1 = HYPOT(alpha0, gamma)
  alpha2 = s*delta + c0*c*gamma0
  alpha3 = s0*gamma0
  ! zero only if A is singular and the system has no solution
  IF (IsBreakdown(alpha1, ipar)) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
    RETURN
  END IF

  c0 = c
  s0 = s
  c = alpha0/alpha1
  s = gamma/alpha1

  ! w(:, id) is the direction before the last one
  w(:, id) = (w(:, iz) - alpha3*w(:, id) - alpha2*w(:, id0))/alpha1
  step = c*eta
  w(:, 9) = w(:, 9) + step*w(:, id)
  w(:, 1) = s*s*w(:, 1) - (step/alpha1)*w(:, iv)
  eta = -s*eta
  fpar(11) = fpar(11) + 10*n

  IF (ipar(3) .EQ. 999) THEN
    ! the caller does the convergence test
    ipar(1) = 10
    ipar(8) = 8*n + 1
    ipar(9) = n + 1
    ipar(10) = 5
    RETURN
  END IF

  IF (IsConverged(n, ipar, 1, fpar, w(1, 1), w(1, id), step)) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 9))
    RETURN
  END IF
  CALL NextProduct(w)
END SUBROUTINE UpdateSolution
END PROCEDURE MINRES

!----------------------------------------------------------------------------
!                                                                        CGNR
!----------------------------------------------------------------------------

MODULE PROCEDURE CGNR
INTEGER(I4B) :: i
REAL(DFP) :: alpha
REAL(DFP) :: zz
REAL(DFP) :: zzm1
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp

! work space:
! wk(:,1) == residual vector R
! wk(:,2) == the conjugate direction vector P
! wk(:,3) == a scratch vector holds A P, or A^T R
! wk(:,4) == a scratch vector holds intermediate results of the
!   preconditioning
! wk(:,5) == a place to hold the modification to SOL

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared

IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(wk)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  alpha = saved_state%reals(1)
  zz = saved_state%reals(2)
  zzm1 = saved_state%reals(3)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%reals(1) = alpha
  saved_state%reals(2) = zz
  saved_state%reals(3) = zzm1
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
END SUBROUTINE store
SUBROUTINE run(wk)
  ! the work array, as 5 vectors of size n
  REAL(DFP), INTENT(INOUT) :: wk(n, 5)
  INTEGER(I4B) :: control_state
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 2
        CYCLE control_flow
      CASE (2)
        control_state = 3
        CYCLE control_flow
      CASE (3)
        control_state = 5
        CYCLE control_flow
      CASE (4)
        control_state = 6
        CYCLE control_flow
      CASE (5)
        control_state = 7
        CYCLE control_flow
      CASE (6)
        control_state = 8
        CYCLE control_flow
      CASE (7)
        control_state = 9
        CYCLE control_flow
      CASE (8)
        control_state = 10
        CYCLE control_flow
      CASE (9)
        control_state = 11
        CYCLE control_flow
      CASE (10)
        control_state = 13
        CYCLE control_flow
      END SELECT
      ! initialization
      CALL InitiateSolver(ipar, fpar, 5*n, 1, lp, rp, wk)
      IF (ipar(1) .LT. 0) RETURN
      ! request for matrix vector multiplication A*x in the initialization
      ipar(1) = 1
      ipar(8) = 1
      ipar(9) = 1 + n
      ipar(10) = 1
      DO i = 1, n
        wk(i, 1) = sol(i)
      END DO
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      DO i = 1, n
        wk(i, 1) = rhs(i) - wk(i, 2)
      END DO
      fpar(11) = fpar(11) + n
      ! if left preconditioned, precondition the initial residual
      IF (lp) THEN
        ipar(1) = 3
        ipar(10) = 2
        RETURN
      END IF
      control_state = 3
      CYCLE control_flow
    CASE (3)
      IF (lp) THEN
        DO i = 1, n
          wk(i, 1) = wk(i, 2)
        END DO
      END IF
      zz = DotProduct(n, wk(:, 1), wk(:, 1))
      fpar(11) = fpar(11) + 2*n
      fpar(3) = SQRT(zz)
      fpar(5) = fpar(3)
      IF (ABS(ipar(3)) .EQ. 2) THEN
        fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
        fpar(11) = fpar(11) + 2*n
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(4) = fpar(1)*fpar(3) + fpar(2)
      END IF
      IF (fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
        ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))) THEN
        fpar(6) = fpar(5)
        control_state = 12
        CYCLE control_flow
      END IF
      ! normal iteration begins here, first half of the iteration
      ! computes the conjugate direction
      control_state = 4
      CYCLE control_flow
    CASE (4)
      CONTINUE
      ! request the caller to perform a A^T r --> wk(:,3)
      IF (lp) THEN
        ipar(1) = 4
        ipar(8) = 1
        IF (rp) THEN
          ipar(9) = n + n + 1
        ELSE
          ipar(9) = 3*n + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 2
      IF (lp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = 1
      END IF
      IF (rp) THEN
        ipar(9) = 3*n + 1
      ELSE
        ipar(9) = n + n + 1
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (rp) THEN
        ipar(1) = 6
        ipar(8) = ipar(9)
        ipar(9) = n + n + 1
        ipar(10) = 5
        RETURN
      END IF
      control_state = 7
      CYCLE control_flow
    CASE (7)
      ipar(7) = ipar(7) + 1
      zzm1 = zz
      zz = DotProduct(n, wk(:, 3), wk(:, 3))
      fpar(11) = fpar(11) + 2*n
      IF (IsBreakdown(zz, ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      IF (ipar(7) .GT. 3) THEN
        alpha = zz/zzm1
        DO i = 1, n
          wk(i, 2) = wk(i, 3) + alpha*wk(i, 2)
        END DO
        fpar(11) = fpar(11) + 2*n
      ELSE
        DO i = 1, n
          wk(i, 2) = wk(i, 3)
        END DO
      END IF
      ! before iteration can continue, we need to compute A * p
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = n + 1
        IF (lp) THEN
          ipar(9) = ipar(8) + n
        ELSE
          ipar(9) = 3*n + 1
        END IF
        ipar(10) = 6
        RETURN
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 3*n + 1
      ELSE
        ipar(9) = n + n + 1
      END IF
      ipar(10) = 7
      RETURN
    CASE (9)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = n + n + 1
        ipar(10) = 8
        RETURN
      END IF
      ! update the solution -- accumulate the changes in w(:,5)
      control_state = 10
      CYCLE control_flow
    CASE (10)
      ipar(7) = ipar(7) + 1
      alpha = DotProduct(n, wk(:, 3), wk(:, 3))
      fpar(11) = fpar(11) + 2*n
      IF (IsBreakdown(alpha, ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = zz/alpha
      DO i = 1, n
        wk(i, 5) = wk(i, 5) + alpha*wk(i, 2)
        wk(i, 1) = wk(i, 1) - alpha*wk(i, 3)
      END DO
      fpar(11) = fpar(11) + 4*n
      ! are we ready to terminate ?
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = 4*n + 1
        ipar(9) = 3*n + 1
        ipar(10) = 9
        RETURN
      END IF
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (ipar(3) .EQ. 999) THEN
        IF (ipar(11) .EQ. 1) THEN
          control_state = 12
          CYCLE control_flow
        ELSE IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
          ipar(1) = -1
          control_state = 12
          CYCLE control_flow
        END IF
      ELSE IF (IsConverged(n, ipar, 2, fpar, wk, wk(1, 2), alpha)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      ! continue the iterations
      control_state = 4
      CYCLE control_flow
    CASE (12)
      IF (rp) THEN
        IF (ipar(1) .LT. 0) ipar(12) = ipar(1)
        ipar(1) = 5
        ipar(8) = 4*n + 1
        ipar(9) = ipar(8) - n
        ipar(10) = 10
        RETURN
      END IF
      control_state = 13
      CYCLE control_flow
    CASE (13)
      IF (rp) THEN
        CALL FinalizeSolver(n, ipar, fpar, sol, wk(1, 4))
      ELSE
        CALL FinalizeSolver(n, ipar, fpar, sol, wk(1, 5))
      END IF
      RETURN
    CASE (14)
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE CGNR

!----------------------------------------------------------------------------
!                                                                        BiCG
!----------------------------------------------------------------------------

MODULE PROCEDURE BiCG
REAL(DFP) :: one
INTEGER(I4B) :: i
REAL(DFP) :: alpha
LOGICAL(LGT) :: rp
LOGICAL(LGT) :: lp

! nfail and rtrue belong to TestResidual
INTEGER(I4B) :: nfail
REAL(DFP) :: rtrue

! work space:
! w(:,1) -- r, the residual
! w(:,2) -- s, the dual of the 'r'
! w(:,3) -- p, the projection direction
! w(:,4) -- q, the dual of the 'p'
! w(:,5) -- v, a scratch vector to store A*p, or A*q.
! w(:,6) -- a scratch vector to store intermediate results
! w(:,7) -- changes in the solution
PARAMETER(one=1.0_DFP)

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  alpha = saved_state%reals(1)
  rp = saved_state%logs(1)
  lp = saved_state%logs(2)
  nfail = saved_state%ints(2)
  rtrue = saved_state%reals(2)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%reals(1) = alpha
  saved_state%logs(1) = rp
  saved_state%logs(2) = lp
  saved_state%ints(2) = nfail
  saved_state%reals(2) = rtrue
END SUBROUTINE store
SUBROUTINE run(w)
  ! the work array, as 7 vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, 7)
  INTEGER(I4B) :: control_state
  ! true if fpar(5) is the norm of b - A x for the present sol
  LOGICAL(LGT) :: isChecked
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  isChecked = .FALSE.
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 2
        CYCLE control_flow
      CASE (2)
        control_state = 3
        CYCLE control_flow
      CASE (3)
        control_state = 5
        CYCLE control_flow
      CASE (4)
        control_state = 6
        CYCLE control_flow
      CASE (5)
        control_state = 7
        CYCLE control_flow
      CASE (6)
        control_state = 8
        CYCLE control_flow
      CASE (7)
        control_state = 9
        CYCLE control_flow
      CASE (8)
        control_state = 10
        CYCLE control_flow
      CASE (9)
        control_state = 11
        CYCLE control_flow
      CASE (10)
        control_state = 13
        CYCLE control_flow
      END SELECT
      ! initialization, initial residual
      CALL InitiateSolver(ipar, fpar, 7*n, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      control_state = 14
      CYCLE control_flow
    CASE (14)
      ! compute the residual of sol, request a matvec
      ipar(1) = 1
      ipar(8) = 3*n + 1
      ipar(9) = ipar(8) + n
      DO i = 1, n
        w(i, 4) = sol(i)
      END DO
      ipar(10) = 1
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      DO i = 1, n
        w(i, 1) = rhs(i) - w(i, 5)
      END DO
      fpar(11) = fpar(11) + n
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = 1
        ipar(9) = n + 1
        ipar(10) = 2
        RETURN
      END IF
      control_state = 3
      CYCLE control_flow
    CASE (3)
      IF (lp) THEN
        DO i = 1, n
          w(i, 1) = w(i, 2)
          w(i, 3) = w(i, 2)
          w(i, 4) = w(i, 2)
        END DO
      ELSE
        DO i = 1, n
          w(i, 2) = w(i, 1)
          w(i, 3) = w(i, 1)
          w(i, 4) = w(i, 1)
        END DO
      END IF
      fpar(7) = DotProduct(n, w(:, 1), w(:, 1))
      fpar(11) = fpar(11) + 2*n
      fpar(5) = SQRT(fpar(7))
      fpar(8) = one
      IF (ipar(13) .GT. 1) THEN
        CALL TestResidual(ipar, fpar, nfail, rtrue, isChecked)
        control_state = MERGE(13, 4, isChecked)
        CYCLE control_flow
      END IF
      nfail = 0
      rtrue = fpar(5)
      fpar(3) = fpar(5)
      IF (ABS(ipar(3)) .EQ. 2) THEN
        fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
        fpar(11) = fpar(11) + 2*n
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(4) = fpar(1)*fpar(3) + fpar(2)
      END IF
      IF (fpar(5) .EQ. 0.0_DFP .OR. &
        (ipar(3) .GE. 0 .AND. fpar(5) .LE. fpar(4))) THEN
        fpar(6) = fpar(5)
        isChecked = .TRUE.
        control_state = 13
        CYCLE control_flow
      END IF
      control_state = 4
      CYCLE control_flow
    CASE (4)
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = n + n + 1
        IF (lp) THEN
          ipar(9) = 4*n + 1
        ELSE
          ipar(9) = 5*n + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = n + n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 5*n + 1
      ELSE
        ipar(9) = 4*n + 1
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = 4*n + 1
        ipar(10) = 5
        RETURN
      END IF
      control_state = 7
      CYCLE control_flow
    CASE (7)
      ipar(7) = ipar(7) + 1
      alpha = DotProduct(n, w(:, 4), w(:, 5))
      fpar(11) = fpar(11) + 2*n
      IF (IsBreakdown(alpha, ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = fpar(7)/alpha
      DO i = 1, n
        w(i, 7) = w(i, 7) + alpha*w(i, 3)
        w(i, 1) = w(i, 1) - alpha*w(i, 5)
      END DO
      fpar(11) = fpar(11) + 4*n
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = 6*n + 1
        ipar(9) = 5*n + 1
        ipar(10) = 6
        RETURN
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      IF (ipar(3) .EQ. 999) THEN
        IF (ipar(11) .EQ. 1) THEN
          control_state = 12
          CYCLE control_flow
        ELSE IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
          ipar(1) = -1
          control_state = 12
          CYCLE control_flow
        END IF
      ELSE IF (IsConverged(n, ipar, 1, fpar, w, w(1, 3), alpha)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      ! A^t * x
      IF (lp) THEN
        ipar(1) = 4
        ipar(8) = 3*n + 1
        IF (rp) THEN
          ipar(9) = 4*n + 1
        ELSE
          ipar(9) = 5*n + 1
        END IF
        ipar(10) = 7
        RETURN
      END IF
      control_state = 9
      CYCLE control_flow
    CASE (9)
      ipar(1) = 2
      IF (lp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = 3*n + 1
      END IF
      IF (rp) THEN
        ipar(9) = 5*n + 1
      ELSE
        ipar(9) = 4*n + 1
      END IF
      ipar(10) = 8
      RETURN
    CASE (10)
      IF (rp) THEN
        ipar(1) = 6
        ipar(8) = ipar(9)
        ipar(9) = 4*n + 1
        ipar(10) = 9
        RETURN
      END IF
      control_state = 11
      CYCLE control_flow
    CASE (11)
      ipar(7) = ipar(7) + 1
      DO i = 1, n
        w(i, 2) = w(i, 2) - alpha*w(i, 5)
      END DO
      fpar(8) = fpar(7)
      fpar(7) = DotProduct(n, w(:, 1), w(:, 2))
      fpar(11) = fpar(11) + 4*n
      IF (IsBreakdown(fpar(7), ipar)) THEN
        ! keep sol if the values are abnormal
        IF (ipar(1) .EQ. -9) RETURN
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = fpar(7)/fpar(8)
      DO i = 1, n
        w(i, 3) = w(i, 1) + alpha*w(i, 3)
        w(i, 4) = w(i, 2) + alpha*w(i, 4)
      END DO
      fpar(11) = fpar(11) + 4*n
      control_state = 4
      CYCLE control_flow
    CASE (12)
      IF (rp) THEN
        IF (ipar(1) .LT. 0) ipar(12) = ipar(1)
        ipar(1) = 5
        ipar(8) = 6*n + 1
        ipar(9) = ipar(8) - n
        ipar(10) = 10
        RETURN
      END IF
      control_state = 13
      CYCLE control_flow
    CASE (13)
      IF (rp) THEN
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 6))
      ELSE
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 7))
      END IF
      IF (NeedsCheck(ipar, isChecked)) THEN
        ! compute b - A x for the new sol, and go on from there if necessary
        w(:, 6) = 0.0_DFP
        w(:, 7) = 0.0_DFP
        ipar(11) = 0
        control_state = 14
        CYCLE control_flow
      END IF
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE BiCG

!----------------------------------------------------------------------------
!                                                                    BiCGStab
!----------------------------------------------------------------------------

MODULE PROCEDURE BiCGStab
REAL(DFP) :: one
INTEGER(I4B) :: i
REAL(DFP) :: alpha
REAL(DFP) :: beta
REAL(DFP) :: rho
REAL(DFP) :: omega
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp

! nfail and rtrue belong to TestResidual
INTEGER(I4B) :: nfail
REAL(DFP) :: rtrue

! work space:
! w(:, 1) = r0, the initial residual vector
! w(:, 2) = r, current residual vector
! w(:, 3) = s
! w(:, 4) = t
! w(:, 5) = v
! w(:, 6) = p
! w(:, 7) = tmp, used in preconditioning, etc.
! w(:, 8) = delta x, the correction to the answer is accumulated
!   here, so that the right-preconditioning may be applied
!   at the end
PARAMETER(one=1.0_DFP)

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run()
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  alpha = saved_state%reals(1)
  beta = saved_state%reals(2)
  rho = saved_state%reals(3)
  omega = saved_state%reals(4)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
  nfail = saved_state%ints(2)
  rtrue = saved_state%reals(5)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%reals(1) = alpha
  saved_state%reals(2) = beta
  saved_state%reals(3) = rho
  saved_state%reals(4) = omega
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
  saved_state%ints(2) = nfail
  saved_state%reals(5) = rtrue
END SUBROUTINE store
SUBROUTINE run()
  INTEGER(I4B) :: control_state
  ! true if fpar(5) is the norm of b - A x for the present sol
  LOGICAL(LGT) :: isChecked
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  isChecked = .FALSE.
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .GT. 0) THEN
        SELECT CASE (ipar(10))
        CASE (1)
          control_state = 2
          CYCLE control_flow
        CASE (2)
          control_state = 3
          CYCLE control_flow
        CASE (3)
          control_state = 5
          CYCLE control_flow
        CASE (4)
          control_state = 6
          CYCLE control_flow
        CASE (5)
          control_state = 7
          CYCLE control_flow
        CASE (6)
          control_state = 8
          CYCLE control_flow
        CASE (7)
          control_state = 9
          CYCLE control_flow
        CASE (8)
          control_state = 10
          CYCLE control_flow
        CASE (9)
          control_state = 11
          CYCLE control_flow
        CASE (10)
          control_state = 13
          CYCLE control_flow
        END SELECT
      ELSE IF (ipar(1) .LT. 0) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      ! call the initialization routine
      CALL InitiateSolver(ipar, fpar, 8*n, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      control_state = 14
      CYCLE control_flow
    CASE (14)
      ! perform a matvec to compute the residual of sol
      ipar(1) = 1
      ipar(8) = 1
      ipar(9) = 1 + n
      DO i = 1, n
        w(i, 1) = sol(i)
      END DO
      ipar(10) = 1
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      DO i = 1, n
        w(i, 1) = rhs(i) - w(i, 2)
      END DO
      fpar(11) = fpar(11) + n
      IF (lp) THEN
        ipar(1) = 3
        ipar(10) = 2
        RETURN
      END IF
      control_state = 3
      CYCLE control_flow
    CASE (3)
      IF (lp) THEN
        DO i = 1, n
          w(i, 1) = w(i, 2)
          w(i, 6) = w(i, 2)
        END DO
      ELSE
        DO i = 1, n
          w(i, 2) = w(i, 1)
          w(i, 6) = w(i, 1)
        END DO
      END IF
      fpar(7) = DotProduct(n, w(:, 1), w(:, 1))
      fpar(11) = fpar(11) + 2*n
      fpar(5) = SQRT(fpar(7))
      IF (ipar(13) .GT. 1) THEN
        CALL TestResidual(ipar, fpar, nfail, rtrue, isChecked)
        control_state = MERGE(13, 4, isChecked)
        CYCLE control_flow
      END IF
      nfail = 0
      rtrue = fpar(5)
      fpar(3) = fpar(5)
      IF (ABS(ipar(3)) .EQ. 2) THEN
        fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
        fpar(11) = fpar(11) + 2*n
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(4) = fpar(1)*fpar(3) + fpar(2)
      END IF
      IF (ipar(3) .GE. 0) fpar(6) = fpar(5)
      IF (fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
        ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))) THEN
        isChecked = .TRUE.
        control_state = 13
        CYCLE control_flow
      END IF
      ! beginning of the iterations
      ! Step (1), v = A p
      control_state = 4
      CYCLE control_flow
    CASE (4)
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = 5*n + 1
        IF (lp) THEN
          ipar(9) = 4*n + 1
        ELSE
          ipar(9) = 6*n + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = 5*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 6*n + 1
      ELSE
        ipar(9) = 4*n + 1
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = 4*n + 1
        ipar(10) = 5
        RETURN
      END IF
      control_state = 7
      CYCLE control_flow
    CASE (7)
      ipar(7) = ipar(7) + 1
      ! step (2)
      alpha = DotProduct(n, w(:, 1), w(:, 5))
      fpar(11) = fpar(11) + 2*n
      IF (IsBreakdown(alpha, ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = fpar(7)/alpha
      fpar(8) = alpha
      ! step (3)
      DO i = 1, n
        w(i, 3) = w(i, 2) - alpha*w(i, 5)
      END DO
      fpar(11) = fpar(11) + 2*n
      ! Step (4): the second matvec -- t = A s
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = n + n + 1
        IF (lp) THEN
          ipar(9) = ipar(8) + n
        ELSE
          ipar(9) = 6*n + 1
        END IF
        ipar(10) = 6
        RETURN
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = n + n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 6*n + 1
      ELSE
        ipar(9) = 3*n + 1
      END IF
      ipar(10) = 7
      RETURN
    CASE (9)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = 3*n + 1
        ipar(10) = 8
        RETURN
      END IF
      control_state = 10
      CYCLE control_flow
    CASE (10)
      ipar(7) = ipar(7) + 1
      ! step (5)
      omega = DotProduct(n, w(:, 4), w(:, 4))
      fpar(11) = fpar(11) + n + n
      IF (.NOT. IsBreakdown(omega, ipar)) THEN
        omega = DotProduct(n, w(:, 4), w(:, 3))/omega
        fpar(11) = fpar(11) + n + n
      END IF
      IF (IsBreakdown(omega, ipar)) THEN
        ! s is the residual after the first half of the step. If it is small
        ! enough, this half gives the solution.
        beta = SQRT(DotProduct(n, w(:, 3), w(:, 3)))
        IF (beta .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
          ipar(3) .NE. 999 .AND. beta .LE. fpar(4))) THEN
          DO i = 1, n
            w(i, 8) = w(i, 8) + fpar(8)*w(i, 6)
          END DO
          fpar(5) = beta
          fpar(6) = beta
        END IF
        control_state = 12
        CYCLE control_flow
      END IF
      fpar(9) = omega
      alpha = fpar(8)
      ! step (6) and (7)
      DO i = 1, n
        w(i, 7) = alpha*w(i, 6) + omega*w(i, 3)
        w(i, 8) = w(i, 8) + w(i, 7)
        w(i, 2) = w(i, 3) - omega*w(i, 4)
      END DO
      fpar(11) = fpar(11) + 6*n + 1
      ! convergence test
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = 7*n + 1
        ipar(9) = 6*n + 1
        ipar(10) = 9
        RETURN
      END IF
      IF (IsConverged(n, ipar, 2, fpar, w(1, 2), w(1, 7), one)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (ipar(3) .EQ. 999) THEN
        IF (ipar(11) .EQ. 1) THEN
          control_state = 12
          CYCLE control_flow
        ELSE IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
          ipar(1) = -1
          control_state = 12
          CYCLE control_flow
        END IF
      END IF
      ! step (8): computing new p and rho
      rho = fpar(7)
      fpar(7) = DotProduct(n, w(:, 2), w(:, 1))
      omega = fpar(9)
      beta = fpar(7)*fpar(8)/(fpar(9)*rho)
      DO i = 1, n
        w(i, 6) = w(i, 2) + beta*(w(i, 6) - omega*w(i, 5))
      END DO
      fpar(11) = fpar(11) + 6*n + 3
      IF (IsBreakdown(fpar(7), ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      control_state = 4
      CYCLE control_flow
    CASE (12)
      IF (rp) THEN
        IF (ipar(1) .LT. 0) ipar(12) = ipar(1)
        ipar(1) = 5
        ipar(8) = 7*n + 1
        ipar(9) = ipar(8) - n
        ipar(10) = 10
        RETURN
      END IF
      control_state = 13
      CYCLE control_flow
    CASE (13)
      IF (rp) THEN
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 7))
      ELSE
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 8))
      END IF
      IF (NeedsCheck(ipar, isChecked)) THEN
        ! compute b - A x for the new sol, and go on from there if necessary
        w(:, 7) = 0.0_DFP
        w(:, 8) = 0.0_DFP
        ipar(11) = 0
        control_state = 14
        CYCLE control_flow
      END IF
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE BiCGStab

!----------------------------------------------------------------------------
!                                                                       IDRS
!----------------------------------------------------------------------------

MODULE PROCEDURE IDRS
! length of the step that reduces the dimension
REAL(DFP) :: omega
! largest residual norm since r was computed as b - A x, and the smallest
! norm of b - A x in the final checks
REAL(DFP) :: rmax, rtrue
! size of the shadow space, and the current step from 1 to s + 1
INTEGER(I4B) :: s, k
! number of final checks without progress
INTEGER(I4B) :: nfail

! work space:
! w(:,1) -- residual vector r
! w(:,2) -- t, the input of the preconditioner, and A z
! w(:,3) -- z = M^{-1} t or M^{-1} r
! w(:,4) -- change in the solution
! w(:,4+1:4+s) -- G = A U
! w(:,4+s+1:4+2s) -- U, the directions
! w(:,4+2s+1:4+3s) -- P, the shadow space with orthonormal vectors
! the rest -- s by s + 2 matrix. The columns 1:s are P^T G, which is lower
!   triangular. The column s+1 is P^T r, and s+2 has the coefficients c

TYPE(SolverState_), SAVE :: shared

IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF

CONTAINS

SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  s = saved_state%ints(1)
  k = saved_state%ints(2)
  nfail = saved_state%ints(3)
  omega = saved_state%reals(1)
  rmax = saved_state%reals(2)
  rtrue = saved_state%reals(3)
END SUBROUTINE load

SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = s
  saved_state%ints(2) = k
  saved_state%ints(3) = nfail
  saved_state%reals(1:3) = [omega, rmax, rtrue]
END SUBROUTINE store

! ipar(10) is the step that needs the answer of the caller
SUBROUTINE run(w)
  ! the work array, as vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, *)
  LOGICAL(LGT) :: lp, rp, isdone
  INTEGER(I4B) :: step

  step = ipar(10)
  IF (ipar(1) .LE. 0) step = 0

  SELECT CASE (step)
  CASE (0)
    s = ipar(5)
    IF (s .LT. 1) s = 4
    s = MIN(s, n)
    ! ask for A sol
    CALL InitiateSolver(ipar, fpar, (3*s + 4)*n + s*(s + 2), 1, lp, rp, w)
    IF (ipar(1) .LT. 0) RETURN
    w(:, 3) = sol
    CALL Ask(1_I4B, 3_I4B, 2_I4B, 1_I4B)

  CASE (1)
    ! initial residual
    ipar(7) = ipar(7) + 1
    ipar(13) = 1
    w(:, 1) = rhs - w(:, 2)
    fpar(3) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
    fpar(5) = fpar(3)
    fpar(11) = fpar(11) + 3*n
    IF (ABS(ipar(3)) .EQ. 2) THEN
      fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
      fpar(11) = fpar(11) + 2*n
    ELSE IF (ipar(3) .NE. 999) THEN
      fpar(4) = fpar(1)*fpar(3) + fpar(2)
    END IF

    isdone = fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
      ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))
    IF (isdone) THEN
      fpar(6) = fpar(5)
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
      RETURN
    END IF
    CALL SetShadowSpace(w(1, 4 + 2*s + 1))
    CALL ResetDirections(w, w(1, 4 + 3*s + 1))
    rmax = fpar(5)
    rtrue = HUGE(rtrue)
    nfail = 0
    CALL NextStep(w, w(1, 4 + 3*s + 1))

  CASE (2)
    ! z = M^{-1} t is ready
    CALL SetDirection(w, w(1, 4 + 3*s + 1))

  CASE (3)
    ! A u is ready
    CALL UpdateDirectionStep(w, w(1, 4 + 3*s + 1))

  CASE (4)
    ! z = M^{-1} r is ready
    CALL Ask(1_I4B, 3_I4B, 2_I4B, 5_I4B)

  CASE (5)
    ! t = A z is ready
    CALL UpdateOmegaStep(w)

  CASE (7)
    ! t = A x is ready
    CALL CheckResidual(w)

  CASE DEFAULT
    ! the caller did the convergence test
    isdone = ipar(11) .EQ. 1
    IF (.NOT. isdone .AND. ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
      ipar(1) = -1
      isdone = .TRUE.
    END IF
    IF (isdone) THEN
      CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
      RETURN
    END IF
    fpar(5) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
    fpar(11) = fpar(11) + 2*n
    CALL NextStep(w, w(1, 4 + 3*s + 1))
  END SELECT
END SUBROUTINE run

! ask for a task with the input w(:, ix) and the output w(:, iy)
SUBROUTINE Ask(task, ix, iy, next)
  INTEGER(I4B), INTENT(IN) :: task, ix, iy, next
  ipar(1) = task
  ipar(8) = (ix - 1)*n + 1
  ipar(9) = (iy - 1)*n + 1
  ipar(10) = next
END SUBROUTINE Ask

! random orthonormal vectors p. They are the same in each solve
SUBROUTINE SetShadowSpace(p)
  REAL(DFP), INTENT(INOUT) :: p(n, s)
  INTEGER(I4B) :: i, j, ipass, iseed, ih

  iseed = 4711
  DO j = 1, s
    DO i = 1, n
      ! generator of Park and Miller, without integer overflow
      ih = iseed/127773
      iseed = 16807*(iseed - ih*127773) - 2836*ih
      IF (iseed .LE. 0) iseed = iseed + 2147483647
      p(i, j) = REAL(iseed, DFP)/2147483647.0_DFP - 0.5_DFP
    END DO
    ! the second pass removes the rounding errors
    DO ipass = 1, 2
      DO i = 1, j - 1
        p(:, j) = p(:, j) - DotProduct(n, p(:, i), p(:, j))*p(:, i)
      END DO
      p(:, j) = p(:, j)/SQRT(DotProduct(n, p(:, j), p(:, j)))
    END DO
  END DO
  fpar(11) = fpar(11) + 4*n*s*(s + 1)
END SUBROUTINE SetShadowSpace

! start without directions: G and U are zero, and P^T G is the unit matrix
SUBROUTINE ResetDirections(w, m)
  REAL(DFP), INTENT(INOUT) :: w(n, *), m(s, s + 2)
  INTEGER(I4B) :: i

  w(:, 5:4 + 2*s) = 0.0_DFP
  m = 0.0_DFP
  DO i = 1, s
    m(i, i) = 1.0_DFP
  END DO
  omega = 1.0_DFP
  k = 1
END SUBROUTINE ResetDirections

! step k is one of the s directions, or the omega step if k is s + 1
SUBROUTINE NextStep(w, m)
  REAL(DFP), INTENT(INOUT) :: w(n, *), m(s, s + 2)
  INTEGER(I4B) :: i

  IF (k .GT. s) THEN
    IF (ipar(2) .NE. 0) THEN
      CALL Ask(3_I4B, 1_I4B, 3_I4B, 4_I4B)
    ELSE
      w(:, 3) = w(:, 1)
      CALL Ask(1_I4B, 3_I4B, 2_I4B, 5_I4B)
    END IF
    RETURN
  END IF

  IF (k .EQ. 1) THEN
    DO i = 1, s
      m(i, s + 1) = DotProduct(n, w(:, 4 + 2*s + i), w(:, 1))
    END DO
    fpar(11) = fpar(11) + 2*n*s
  END IF

  ! solve P^T G c = P^T r, and set t = r - G c. Then t is orthogonal to P
  w(:, 2) = w(:, 1)
  DO i = k, s
    m(i, s + 2) = (m(i, s + 1) - &
      DOT_PRODUCT(m(i, k:i - 1), m(k:i - 1, s + 2)))/m(i, i)
    w(:, 2) = w(:, 2) - m(i, s + 2)*w(:, 4 + i)
  END DO
  fpar(11) = fpar(11) + 2*n*(s - k + 1)

  IF (ipar(2) .NE. 0) THEN
    CALL Ask(3_I4B, 2_I4B, 3_I4B, 2_I4B)
  ELSE
    w(:, 3) = w(:, 2)
    CALL SetDirection(w, m)
  END IF
END SUBROUTINE NextStep

! u(k) = omega z + U c, and ask for A u(k)
SUBROUTINE SetDirection(w, m)
  REAL(DFP), INTENT(INOUT) :: w(n, *)
  REAL(DFP), INTENT(IN) :: m(s, s + 2)
  INTEGER(I4B) :: i, iu

  iu = 4 + s + k
  w(:, iu) = omega*w(:, 3) + m(k, s + 2)*w(:, iu)
  DO i = k + 1, s
    w(:, iu) = w(:, iu) + m(i, s + 2)*w(:, 4 + s + i)
  END DO
  fpar(11) = fpar(11) + 2*n*(s - k + 1) + n
  CALL Ask(1_I4B, iu, 4 + k, 3_I4B)
END SUBROUTINE SetDirection

! g(k) = A u(k) is ready. Make it orthogonal to p(1:k-1), and update the
! solution such that r is orthogonal to p(1:k)
SUBROUTINE UpdateDirectionStep(w, m)
  REAL(DFP), INTENT(INOUT) :: w(n, *), m(s, s + 2)
  REAL(DFP) :: alpha, beta
  INTEGER(I4B) :: i, ig, iu, ip

  ipar(7) = ipar(7) + 1
  ig = 4 + k
  iu = 4 + s + k
  ip = 4 + 2*s
  DO i = 1, k - 1
    alpha = DotProduct(n, w(:, ip + i), w(:, ig))/m(i, i)
    w(:, ig) = w(:, ig) - alpha*w(:, 4 + i)
    w(:, iu) = w(:, iu) - alpha*w(:, 4 + s + i)
  END DO
  DO i = k, s
    m(i, k) = DotProduct(n, w(:, ip + i), w(:, ig))
  END DO
  fpar(11) = fpar(11) + 6*n*(k - 1) + 2*n*(s - k + 1)

  IF (IsBreakdown(m(k, k), ipar)) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
    RETURN
  END IF
  beta = m(k, s + 1)/m(k, k)
  w(:, 1) = w(:, 1) - beta*w(:, ig)
  w(:, 4) = w(:, 4) + beta*w(:, iu)
  m(k + 1:s, s + 1) = m(k + 1:s, s + 1) - beta*m(k + 1:s, k)
  fpar(11) = fpar(11) + 4*n

  k = k + 1
  CALL TestConvergence(w, iu, beta)
END SUBROUTINE UpdateDirectionStep

! t = A z is ready. Reduce the residual with the step omega z
SUBROUTINE UpdateOmegaStep(w)
  REAL(DFP), INTENT(INOUT) :: w(n, *)
  ! smallest cosine of the angle between t and r. A smaller one gives a
  ! small omega, and the next steps are then not accurate
  REAL(DFP), PARAMETER :: minCosine = 0.7_DFP
  REAL(DFP) :: tnorm, rnorm, cosine

  ipar(7) = ipar(7) + 1
  rnorm = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
  tnorm = SQRT(DotProduct(n, w(:, 2), w(:, 2)))
  fpar(11) = fpar(11) + 6*n
  IF (IsBreakdown(tnorm, ipar)) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
    RETURN
  END IF
  cosine = DotProduct(n, w(:, 2), w(:, 1))/tnorm/rnorm
  IF (ABS(cosine) .LT. minCosine) cosine = SIGN(minCosine, cosine)
  omega = cosine*rnorm/tnorm

  w(:, 1) = w(:, 1) - omega*w(:, 2)
  w(:, 4) = w(:, 4) + omega*w(:, 3)
  fpar(11) = fpar(11) + 4*n
  k = 1
  CALL TestConvergence(w, 3_I4B, omega)
END SUBROUTINE UpdateOmegaStep

! the solution changed by alpha w(:, id). Stop, or go to step k
SUBROUTINE TestConvergence(w, id, alpha)
  REAL(DFP), INTENT(INOUT) :: w(n, *)
  INTEGER(I4B), INTENT(IN) :: id
  REAL(DFP), INTENT(IN) :: alpha
  LOGICAL(LGT) :: isdone, isfinal, islarge

  IF (ipar(3) .EQ. 999) THEN
    ! the caller does the convergence test
    CALL Ask(10_I4B, 4_I4B, 2_I4B, 6_I4B)
    RETURN
  END IF

  isdone = IsConverged(n, ipar, 1, fpar, w(1, 1), w(1, id), alpha)
  rmax = MAX(rmax, fpar(5))

  ! r comes from a recurrence, and its rounding errors are proportional to
  ! rmax. Compute b - A x if r is much smaller than rmax and the errors are
  ! not small, and always before the solver stops
  isfinal = isdone .AND. ipar(1) .GT. 0
  islarge = .NOT. isdone .AND. k .EQ. 1 .AND. &
    fpar(5) .LT. 1.0E-2_DFP*rmax .AND. &
    1.0E+3_DFP*EPSILON(rmax)*rmax .GT. fpar(4)
  IF (ipar(3) .GT. 0 .AND. (isfinal .OR. islarge)) THEN
    w(:, 3) = sol + w(:, 4)
    CALL Ask(1_I4B, 3_I4B, 2_I4B, 7_I4B)
    RETURN
  END IF

  IF (.NOT. isdone .AND. fpar(5) .EQ. 0.0_DFP) THEN
    ! exact solution
    fpar(6) = 0.0_DFP
    isdone = .TRUE.
  END IF
  IF (isdone) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
    RETURN
  END IF
  CALL NextStep(w, w(1, 4 + 3*s + 1))
END SUBROUTINE TestConvergence

! t = A x is ready. Stop if b - A x is small enough. Otherwise, continue with
! it as the residual
SUBROUTINE CheckResidual(w)
  REAL(DFP), INTENT(INOUT) :: w(n, *)
  ! the largest number of final checks without progress
  INTEGER(I4B), PARAMETER :: maxFail = 5
  LOGICAL(LGT) :: isdone, isfinal

  ipar(7) = ipar(7) + 1
  ipar(13) = ipar(13) + 1
  w(:, 1) = rhs - w(:, 2)
  fpar(5) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
  fpar(6) = fpar(5)
  fpar(11) = fpar(11) + 4*n
  rmax = fpar(5)
  k = 1

  ! ipar(11) is 1 if the norm from the recurrence was small enough
  isfinal = ipar(11) .EQ. 1
  isdone = .NOT. fpar(5) .GT. fpar(4)
  IF (isfinal .AND. .NOT. isdone) THEN
    ! the vectors have large rounding errors too, so do not use them again
    ipar(11) = 0
    CALL ResetDirections(w, w(1, 4 + 3*s + 1))
    nfail = nfail + 1
    IF (fpar(5) .LT. 0.5_DFP*rtrue) nfail = 0
    rtrue = MIN(rtrue, fpar(5))
  END IF

  IF (.NOT. isdone) THEN
    IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
      ipar(1) = -1
      isdone = .TRUE.
    ELSE IF (nfail .GE. maxFail) THEN
      ! the limit is too small for the rounding errors of A x
      ipar(1) = -10
      isdone = .TRUE.
    END IF
  END IF

  IF (isdone) THEN
    CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 4))
    RETURN
  END IF
  CALL NextStep(w, w(1, 4 + 3*s + 1))
END SUBROUTINE CheckResidual
END PROCEDURE IDRS

!----------------------------------------------------------------------------
!                                                                       TFQMR
!----------------------------------------------------------------------------

MODULE PROCEDURE TFQMR
REAL(DFP) :: one
REAL(DFP) :: zero
INTEGER(I4B) :: i
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp
REAL(DFP) :: eta
REAL(DFP) :: sigma
REAL(DFP) :: theta
REAL(DFP) :: te
REAL(DFP) :: alpha
REAL(DFP) :: rho
REAL(DFP) :: tao

! nfail and rtrue belong to TestResidual
INTEGER(I4B) :: nfail
REAL(DFP) :: rtrue

! work space:
! w(:,1) -- R, residual
! w(:,2) -- R0, the initial residual
! w(:,3) -- W
! w(:,4) -- Y
! w(:,5) -- Z
! w(:,6) -- A * Y
! w(:,7) -- A * Z
! w(:,8) -- V
! w(:,9) -- D
! w(:,10) -- intermediate results of preconditioning
! w(:,11) -- changes in the solution
PARAMETER(one=1.0_DFP, zero=0.0_DFP)

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  eta = saved_state%reals(1)
  sigma = saved_state%reals(2)
  theta = saved_state%reals(3)
  te = saved_state%reals(4)
  alpha = saved_state%reals(5)
  rho = saved_state%reals(6)
  tao = saved_state%reals(7)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
  nfail = saved_state%ints(2)
  rtrue = saved_state%reals(8)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%reals(1) = eta
  saved_state%reals(2) = sigma
  saved_state%reals(3) = theta
  saved_state%reals(4) = te
  saved_state%reals(5) = alpha
  saved_state%reals(6) = rho
  saved_state%reals(7) = tao
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
  saved_state%ints(2) = nfail
  saved_state%reals(8) = rtrue
END SUBROUTINE store
SUBROUTINE run(w)
  ! the work array, as 11 vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, 11)
  INTEGER(I4B) :: control_state
  ! true if fpar(5) is the norm of b - A x for the present sol
  LOGICAL(LGT) :: isChecked
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  isChecked = .FALSE.
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 2
        CYCLE control_flow
      CASE (2)
        control_state = 3
        CYCLE control_flow
      CASE (3)
        control_state = 5
        CYCLE control_flow
      CASE (4)
        control_state = 6
        CYCLE control_flow
      CASE (5)
        control_state = 7
        CYCLE control_flow
      CASE (6)
        control_state = 8
        CYCLE control_flow
      CASE (7)
        control_state = 9
        CYCLE control_flow
      CASE (8)
        control_state = 10
        CYCLE control_flow
      CASE (9)
        control_state = 11
        CYCLE control_flow
      CASE (10)
        control_state = 13
        CYCLE control_flow
      END SELECT
      ! initializations
      CALL InitiateSolver(ipar, fpar, 11*n, 2, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      control_state = 14
      CYCLE control_flow
    CASE (14)
      ! perform a matvec to compute the residual of sol
      ipar(1) = 1
      ipar(8) = 1
      ipar(9) = 1 + 6*n
      DO i = 1, n
        w(i, 1) = sol(i)
      END DO
      ipar(10) = 1
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      DO i = 1, n
        w(i, 1) = rhs(i) - w(i, 7)
        w(i, 9) = zero
      END DO
      fpar(11) = fpar(11) + n
      IF (lp) THEN
        ipar(1) = 3
        ipar(9) = n + 1
        ipar(10) = 2
        RETURN
      END IF
      control_state = 3
      CYCLE control_flow
    CASE (3)
      CONTINUE
      IF (lp) THEN
        DO i = 1, n
          w(i, 1) = w(i, 2)
          w(i, 3) = w(i, 2)
        END DO
      ELSE
        DO i = 1, n
          w(i, 2) = w(i, 1)
          w(i, 3) = w(i, 1)
        END DO
      END IF
      fpar(5) = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
      tao = fpar(5)
      te = zero
      rho = zero
      fpar(11) = fpar(11) + n + n
      IF (ipar(13) .GT. 1) THEN
        CALL TestResidual(ipar, fpar, nfail, rtrue, isChecked)
        control_state = MERGE(13, 4, isChecked)
        CYCLE control_flow
      END IF
      nfail = 0
      rtrue = fpar(5)
      fpar(3) = fpar(5)
      IF (ABS(ipar(3)) .EQ. 2) THEN
        fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
        fpar(11) = fpar(11) + n + n
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(4) = fpar(1)*tao + fpar(2)
      END IF
      IF (fpar(5) .EQ. 0.0_DFP .OR. (ipar(3) .GE. 0 .AND. &
        ipar(3) .NE. 999 .AND. fpar(5) .LE. fpar(4))) THEN
        fpar(6) = fpar(5)
        isChecked = .TRUE.
        control_state = 13
        CYCLE control_flow
      END IF
      ! begin iteration
      control_state = 4
      CYCLE control_flow
    CASE (4)
      sigma = rho
      rho = DotProduct(n, w(:, 2), w(:, 3))
      fpar(11) = fpar(11) + n + n
      IF (IsBreakdown(rho, ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      IF (sigma .EQ. zero) THEN
        ! first step after the residual was computed
        alpha = zero
      ELSE
        alpha = rho/sigma
      END IF
      DO i = 1, n
        w(i, 4) = w(i, 3) + alpha*w(i, 5)
      END DO
      fpar(11) = fpar(11) + n + n
      ! A * x -- with preconditioning
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = 3*n + 1
        IF (lp) THEN
          ipar(9) = 5*n + 1
        ELSE
          ipar(9) = 9*n + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = 3*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 9*n + 1
      ELSE
        ipar(9) = 5*n + 1
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = 5*n + 1
        ipar(10) = 5
        RETURN
      END IF
      control_state = 7
      CYCLE control_flow
    CASE (7)
      ipar(7) = ipar(7) + 1
      DO i = 1, n
        w(i, 8) = w(i, 6) + alpha*(w(i, 7) + alpha*w(i, 8))
      END DO
      sigma = DotProduct(n, w(:, 2), w(:, 8))
      fpar(11) = fpar(11) + 6*n
      IF (IsBreakdown(sigma, ipar)) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = rho/sigma
      DO i = 1, n
        w(i, 5) = w(i, 4) - alpha*w(i, 8)
      END DO
      fpar(11) = fpar(11) + 2*n
      ! the second A * x
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = 4*n + 1
        IF (lp) THEN
          ipar(9) = 6*n + 1
        ELSE
          ipar(9) = 9*n + 1
        END IF
        ipar(10) = 6
        RETURN
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = 4*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 9*n + 1
      ELSE
        ipar(9) = 6*n + 1
      END IF
      ipar(10) = 7
      RETURN
    CASE (9)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = 6*n + 1
        ipar(10) = 8
        RETURN
      END IF
      control_state = 10
      CYCLE control_flow
    CASE (10)
      ipar(7) = ipar(7) + 1
      DO i = 1, n
        w(i, 3) = w(i, 3) - alpha*w(i, 6)
      END DO
      ! update I
      theta = DotProduct(n, w(:, 3), w(:, 3))/(tao*tao)
      sigma = one/(one + theta)
      tao = tao*SQRT(sigma*theta)
      fpar(11) = fpar(11) + 4*n + 6
      IF (IsBreakdown(tao, ipar)) THEN
        ! the solution is exact after this update
        IF (tao .EQ. zero) THEN
          DO i = 1, n
            w(i, 9) = w(i, 4) + (te/alpha)*w(i, 9)
            w(i, 11) = w(i, 11) + sigma*alpha*w(i, 9)
          END DO
          fpar(5) = zero
          fpar(6) = zero
        END IF
        control_state = 12
        CYCLE control_flow
      END IF
      eta = sigma*alpha
      sigma = te/alpha
      te = theta*eta
      DO i = 1, n
        w(i, 9) = w(i, 4) + sigma*w(i, 9)
        w(i, 11) = w(i, 11) + eta*w(i, 9)
        w(i, 3) = w(i, 3) - alpha*w(i, 7)
      END DO
      fpar(11) = fpar(11) + 6*n + 6
      IF (ipar(7) .EQ. 3) THEN
        IF (ipar(3) .EQ. -1) THEN
          fpar(3) = ABS(eta)*SQRT(DotProduct(n, w(:, 9), w(:, 9)))
          fpar(4) = fpar(1)*fpar(3) + fpar(2)
          fpar(11) = fpar(11) + n + n + 4
        END IF
      END IF
      ! update II
      theta = DotProduct(n, w(:, 3), w(:, 3))/(tao*tao)
      sigma = one/(one + theta)
      tao = tao*SQRT(sigma*theta)
      fpar(11) = fpar(11) + 8 + 2*n
      IF (IsBreakdown(tao, ipar)) THEN
        ! the solution is exact after this update
        IF (tao .EQ. zero) THEN
          DO i = 1, n
            w(i, 9) = w(i, 5) + (te/alpha)*w(i, 9)
            w(i, 11) = w(i, 11) + sigma*alpha*w(i, 9)
          END DO
          fpar(5) = zero
          fpar(6) = zero
        END IF
        control_state = 12
        CYCLE control_flow
      END IF
      eta = sigma*alpha
      sigma = te/alpha
      te = theta*eta
      DO i = 1, n
        w(i, 9) = w(i, 5) + sigma*w(i, 9)
        w(i, 11) = w(i, 11) + eta*w(i, 9)
      END DO
      fpar(11) = fpar(11) + 4*n + 3
      ! this is the correct over-estimate
      ! fpar(5) = sqrt(real(ipar(7)+1)) * tao
      ! this is an approximation
      fpar(5) = tao
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = 10*n + 1
        ipar(9) = 9*n + 1
        ipar(10) = 9
        RETURN
      ELSE IF (ipar(3) .LT. 0) THEN
        fpar(6) = ABS(eta)*SQRT(DotProduct(n, w(:, 9), w(:, 9)))
        fpar(11) = fpar(11) + n + n + 2
      ELSE
        fpar(6) = fpar(5)
      END IF
      IF (fpar(6) .GT. fpar(4) .AND. (ipar(7) .LT. ipar(6) .OR. &
        ipar(6) .LE. 0)) THEN
        control_state = 4
        CYCLE control_flow
      END IF
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 0) THEN
        IF (ipar(6) .LE. 0 .OR. ipar(7) .LT. ipar(6)) THEN
          control_state = 4
          CYCLE control_flow
        END IF
        ipar(1) = -1
      END IF
      ! clean up
      control_state = 12
      CYCLE control_flow
    CASE (12)
      IF (rp) THEN
        IF (ipar(1) .LT. 0) ipar(12) = ipar(1)
        ipar(1) = 5
        ipar(8) = 10*n + 1
        ipar(9) = ipar(8) - n
        ipar(10) = 10
        RETURN
      END IF
      control_state = 13
      CYCLE control_flow
    CASE (13)
      IF (rp) THEN
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 10))
      ELSE
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 11))
      END IF
      IF (NeedsCheck(ipar, isChecked)) THEN
        ! compute b - A x for the new sol, and go on from there if necessary
        w(:, 10) = 0.0_DFP
        w(:, 11) = 0.0_DFP
        ipar(11) = 0
        control_state = 14
        CYCLE control_flow
      END IF
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE TFQMR

!----------------------------------------------------------------------------
!                                                                         FOM
!----------------------------------------------------------------------------

MODULE PROCEDURE FOM
REAL(DFP) :: one
REAL(DFP) :: zero
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: idx
INTEGER(I4B) :: k
INTEGER(I4B) :: m
INTEGER(I4B) :: ptr
INTEGER(I4B) :: p2
INTEGER(I4B) :: prs
INTEGER(I4B) :: hes
INTEGER(I4B) :: vc
INTEGER(I4B) :: vs
INTEGER(I4B) :: vrn
REAL(DFP) :: alpha
REAL(DFP) :: c
REAL(DFP) :: s
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp

! the work space in `w' is used as follows:
! (1) the basis for the Krylov subspace, size n*(m+1);
! (2) the Hessenberg matrix, only the upper triangular
! portion of the matrix is stored, size (m+1)*m/2 + 1
! (3) three vectors, all are of size m, they are
! the cosine and sine of the Givens rotations, the third one holds
! the residuals, it is of size m+1.
PARAMETER(one=1.0_DFP, zero=0.0_DFP)
! local variables, ptr and p2 are temporary pointers,
! hes points to the Hessenberg matrix,
! vc, vs point to the cosines and sines of the Givens rotations
! vrn points to the vectors of residual norms, more precisely
! the right hand side of the least square problem solved.

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run()
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  ii = saved_state%ints(2)
  idx = saved_state%ints(3)
  k = saved_state%ints(4)
  m = saved_state%ints(5)
  ptr = saved_state%ints(6)
  p2 = saved_state%ints(7)
  prs = saved_state%ints(8)
  hes = saved_state%ints(9)
  vc = saved_state%ints(10)
  vs = saved_state%ints(11)
  vrn = saved_state%ints(12)
  alpha = saved_state%reals(1)
  c = saved_state%reals(2)
  s = saved_state%reals(3)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%ints(2) = ii
  saved_state%ints(3) = idx
  saved_state%ints(4) = k
  saved_state%ints(5) = m
  saved_state%ints(6) = ptr
  saved_state%ints(7) = p2
  saved_state%ints(8) = prs
  saved_state%ints(9) = hes
  saved_state%ints(10) = vc
  saved_state%ints(11) = vs
  saved_state%ints(12) = vrn
  saved_state%reals(1) = alpha
  saved_state%reals(2) = c
  saved_state%reals(3) = s
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
END SUBROUTINE store
SUBROUTINE run()
  INTEGER(I4B) :: control_state
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 3
        CYCLE control_flow
      CASE (2)
        control_state = 4
        CYCLE control_flow
      CASE (3)
        control_state = 6
        CYCLE control_flow
      CASE (4)
        control_state = 7
        CYCLE control_flow
      CASE (5)
        control_state = 8
        CYCLE control_flow
      CASE (6)
        control_state = 10
        CYCLE control_flow
      CASE (7)
        control_state = 11
        CYCLE control_flow
      END SELECT
      ! initialization
      IF (ipar(5) .LE. 1) THEN
        m = 15
      ELSE
        m = ipar(5)
      END IF
      idx = n*(m + 1)
      hes = idx + n
      vc = hes + (m + 1)*m/2 + 1
      vs = vc + m
      vrn = vs + m
      i = vrn + m + 1
      CALL InitiateSolver(ipar, fpar, i, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      ! request for matrix vector multiplication A*x in the initialization
      control_state = 2
      CYCLE control_flow
    CASE (2)
      ipar(1) = 1
      ipar(8) = n + 1
      ipar(9) = 1
      ipar(10) = 1
      k = 0
      DO i = 1, n
        w(n + i) = sol(i)
      END DO
      RETURN
    CASE (3)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      IF (lp) THEN
        DO i = 1, n
          w(n + i) = rhs(i) - w(i)
        END DO
        ipar(1) = 3
        ipar(10) = 2
        RETURN
      ELSE
        DO i = 1, n
          w(i) = rhs(i) - w(i)
        END DO
      END IF
      fpar(11) = fpar(11) + n
      control_state = 4
      CYCLE control_flow
    CASE (4)
      alpha = SQRT(DotProduct(n, w, w))
      fpar(11) = fpar(11) + 2*n + 1
      IF (ipar(7) .EQ. 1 .AND. ipar(3) .NE. 999) THEN
        IF (ABS(ipar(3)) .EQ. 2) THEN
          fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
          fpar(11) = fpar(11) + 2*n
        ELSE
          fpar(4) = fpar(1)*alpha + fpar(2)
        END IF
        fpar(3) = alpha
      END IF
      fpar(5) = alpha
      w(vrn + 1) = alpha
      IF (alpha .EQ. zero .OR. (alpha .LE. fpar(4) .AND. &
        ipar(3) .GE. 0 .AND. ipar(3) .NE. 999)) THEN
        ipar(1) = 0
        fpar(6) = alpha
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = one/alpha
      DO ii = 1, n
        w(ii) = alpha*w(ii)
      END DO
      fpar(11) = fpar(11) + n
      ! request for (1) right preconditioning
      ! (2) matrix vector multiplication
      ! (3) left preconditioning
      control_state = 5
      CYCLE control_flow
    CASE (5)
      k = k + 1
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = k*n - n + 1
        IF (lp) THEN
          ipar(9) = k*n + 1
        ELSE
          ipar(9) = idx + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 6
      CYCLE control_flow
    CASE (6)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = (k - 1)*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = idx + 1
      ELSE
        ipar(9) = 1 + k*n
      END IF
      ipar(10) = 4
      RETURN
    CASE (7)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = k*n + 1
        ipar(10) = 5
        RETURN
      END IF
      ! Modified Gram-Schmidt orthogonalization procedure
      ! temporary pointer 'ptr' is pointing to the current column of the
      ! Hessenberg matrix. 'p2' points to the new basis vector
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ipar(7) = ipar(7) + 1
      ptr = k*(k - 1)/2 + hes
      p2 = ipar(9)
      CALL GramSchmidt(.FALSE., n, n, k + 1, k + 1, fpar(11), w, &
        w(ptr + 1:), ipar(12))
      IF (ipar(12) .EQ. -1 .OR. ipar(12) .EQ. -2) THEN
        ! there is no new column, so use the earlier ones
        DO i = 1, k
          w(ptr + i) = zero
        END DO
        alpha = fpar(5)
        control_state = 9
        CYCLE control_flow
      END IF
      ! apply previous Givens rotations to column.
      p2 = ptr + 1
      DO i = 1, k - 1
        ptr = p2
        p2 = p2 + 1
        alpha = w(ptr)
        c = w(vc + i)
        s = w(vs + i)
        w(ptr) = c*alpha + s*w(p2)
        w(p2) = c*w(p2) - s*alpha
      END DO
      IF (ipar(12) .EQ. -3) THEN
        ! The Krylov subspace contains the exact solution, unless the pivot
        ! is zero up to rounding. Then the matrix is singular.
        i = hes + k*(k - 1)/2
        IF (ABS(w(p2)) .LE. EPSILON(one)*NORM2(w(i + 1:i + k))) THEN
          w(p2) = zero
          alpha = fpar(5)
          control_state = 9
          CYCLE control_flow
        END IF
        ipar(12) = 0
      END IF
      ! residual norm at current stage
      fpar(11) = fpar(11) + 6*k
      prs = vrn + k
      alpha = fpar(5)
      IF (w(p2) .NE. zero) alpha = ABS(w(p2 + 1)*w(prs)/w(p2))
      fpar(5) = alpha
      IF ((k .GE. m) .OR. alpha .EQ. zero .OR. &
        (ipar(3) .GE. 0 .AND. alpha .LE. fpar(4)) .OR. &
        (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6))) THEN
        control_state = 9
        CYCLE control_flow
      END IF
      CALL GivensRotation(w(p2), w(p2 + 1), c, s)
      w(vc + k) = c
      w(vs + k) = s
      alpha = -s*w(prs)
      w(prs) = c*w(prs)
      w(prs + 1) = alpha
      IF (w(p2) .NE. zero) THEN
        control_state = 5
        CYCLE control_flow
      END IF
      ! update the approximate solution, first solve the upper triangular
      ! system, temporary pointer ptr points to the Hessenberg matrix,
      ! prs points to the right-hand-side (also the solution) of the system.
      control_state = 9
      CYCLE control_flow
    CASE (9)
      ptr = hes + k*(k + 1)/2
      prs = vrn + k
      IF (w(ptr) .EQ. zero) THEN
        ! if the diagonal elements of the last column is zero, reduce k by 1
        ! so that a smaller triangular system is solved
        k = k - 1
        IF (k .GT. 0) THEN
          control_state = 9
          CYCLE control_flow
        ELSE
          ipar(1) = -3
          ipar(12) = -4
          control_state = 12
          CYCLE control_flow
        END IF
      END IF
      w(prs) = w(prs)/w(ptr)
      DO i = k - 1, 1, -1
        ptr = ptr - i - 1
        DO ii = 1, i
          w(vrn + ii) = w(vrn + ii) - w(prs)*w(ptr + ii)
        END DO
        prs = prs - 1
        w(prs) = w(prs)/w(ptr)
      END DO
      DO ii = 1, n
        w(ii) = w(ii)*w(prs)
      END DO
      DO i = 1, k - 1
        prs = prs + 1
        ptr = i*n
        DO ii = 1, n
          w(ii) = w(ii) + w(prs)*w(ptr + ii)
        END DO
      END DO
      fpar(11) = fpar(11) + 2*(k - 1)*n + n + k*(k + 1)
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = 1
        ipar(9) = idx + 1
        ipar(10) = 6
        RETURN
      END IF
      control_state = 10
      CYCLE control_flow
    CASE (10)
      IF (rp) THEN
        DO i = 1, n
          sol(i) = sol(i) + w(idx + i)
        END DO
      ELSE
        DO i = 1, n
          sol(i) = sol(i) + w(i)
        END DO
      END IF
      fpar(11) = fpar(11) + n
      ! process the complete stopping criteria
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = -1
        ipar(9) = idx + 1
        ipar(10) = 7
        RETURN
      ELSE IF (ipar(3) .LT. 0) THEN
        IF (ipar(7) .LE. m + 1) THEN
          fpar(3) = ABS(w(vrn + 1))
          IF (ipar(3) .EQ. -1) fpar(4) = fpar(1)*fpar(3) + fpar(2)
        END IF
        alpha = ABS(w(vrn + k))
      END IF
      fpar(6) = alpha
      ! do we need to restart ?
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (ipar(12) .NE. 0) THEN
        ipar(1) = -3
        control_state = 12
        CYCLE control_flow
      END IF
      IF (fpar(5) .NE. zero .AND. &
        (ipar(7) .LT. ipar(6) .OR. ipar(6) .LE. 0)) THEN
        IF (ipar(3) .NE. 999) THEN
          IF (fpar(6) .GT. fpar(4)) THEN
            control_state = 2
            CYCLE control_flow
          END IF
        ELSE
          IF (ipar(11) .EQ. 0) THEN
            control_state = 2
            CYCLE control_flow
          END IF
        END IF
      END IF
      ! termination, set error code, compute convergence rate
      IF (ipar(1) .GT. 0) THEN
        IF (fpar(5) .EQ. zero) THEN
          ipar(1) = 0
        ELSE IF (ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 1) THEN
          ipar(1) = 0
        ELSE IF (ipar(3) .NE. 999 .AND. fpar(6) .LE. fpar(4)) THEN
          ipar(1) = 0
        ELSE IF (ipar(7) .GE. ipar(6) .AND. ipar(6) .GT. 0) THEN
          ipar(1) = -1
        ELSE
          ipar(1) = -10
        END IF
      END IF
      control_state = 12
      CYCLE control_flow
    CASE (12)
      IF (fpar(3) .NE. zero .AND. fpar(6) .NE. zero .AND. &
        ipar(7) .GT. ipar(13)) THEN
        fpar(7) = LOG10(fpar(3)/fpar(6))/REAL(ipar(7) - ipar(13), DFP)
      ELSE
        fpar(7) = zero
      END IF
      RETURN
    CASE (13)
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE FOM

!----------------------------------------------------------------------------
!                                                                       GMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE GMRES
REAL(DFP) :: one
REAL(DFP) :: zero
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: idx
INTEGER(I4B) :: k
INTEGER(I4B) :: m
INTEGER(I4B) :: ptr
INTEGER(I4B) :: p2
INTEGER(I4B) :: hess
INTEGER(I4B) :: vc
INTEGER(I4B) :: vs
INTEGER(I4B) :: vrn
REAL(DFP) :: alpha
REAL(DFP) :: c
REAL(DFP) :: s
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp

! the space of the `w' is used as follows:
! (1) the basis for the Krylov subspace, size n*(m+1);
! (2) the Hessenberg matrix, only the upper triangular
! portion of the matrix is stored, size (m+1)*m/2 + 1
! (3) three vectors, all are of size m, they are
! the cosine and sine of the Givens rotations, the third one holds
! the residuals, it is of size m+1.
PARAMETER(one=1.0_DFP, zero=0.0_DFP)
! local variables, ptr and p2 are temporary pointers,
! hess points to the Hessenberg matrix,
! vc, vs point to the cosines and sines of the Givens rotations
! vrn points to the vectors of residual norms, more precisely
! the right hand side of the least square problem solved.

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run()
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  ii = saved_state%ints(2)
  idx = saved_state%ints(3)
  k = saved_state%ints(4)
  m = saved_state%ints(5)
  ptr = saved_state%ints(6)
  p2 = saved_state%ints(7)
  hess = saved_state%ints(8)
  vc = saved_state%ints(9)
  vs = saved_state%ints(10)
  vrn = saved_state%ints(11)
  alpha = saved_state%reals(1)
  c = saved_state%reals(2)
  s = saved_state%reals(3)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%ints(2) = ii
  saved_state%ints(3) = idx
  saved_state%ints(4) = k
  saved_state%ints(5) = m
  saved_state%ints(6) = ptr
  saved_state%ints(7) = p2
  saved_state%ints(8) = hess
  saved_state%ints(9) = vc
  saved_state%ints(10) = vs
  saved_state%ints(11) = vrn
  saved_state%reals(1) = alpha
  saved_state%reals(2) = c
  saved_state%reals(3) = s
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
END SUBROUTINE store
SUBROUTINE run()
  INTEGER(I4B) :: control_state
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 3
        CYCLE control_flow
      CASE (2)
        control_state = 4
        CYCLE control_flow
      CASE (3)
        control_state = 6
        CYCLE control_flow
      CASE (4)
        control_state = 7
        CYCLE control_flow
      CASE (5)
        control_state = 8
        CYCLE control_flow
      CASE (6)
        control_state = 10
        CYCLE control_flow
      CASE (7)
        control_state = 11
        CYCLE control_flow
      END SELECT
      ! initialization
      IF (ipar(5) .LE. 1) THEN
        m = 15
      ELSE
        m = ipar(5)
      END IF
      idx = n*(m + 1)
      hess = idx + n
      vc = hess + (m + 1)*m/2 + 1
      vs = vc + m
      vrn = vs + m
      i = vrn + m + 1
      CALL InitiateSolver(ipar, fpar, i, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      ! request for matrix vector multiplication A*x in the initialization
      control_state = 2
      CYCLE control_flow
    CASE (2)
      ipar(1) = 1
      ipar(8) = n + 1
      ipar(9) = 1
      ipar(10) = 1
      k = 0
      DO i = 1, n
        w(n + i) = sol(i)
      END DO
      RETURN
    CASE (3)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      IF (lp) THEN
        DO i = 1, n
          w(n + i) = rhs(i) - w(i)
        END DO
        ipar(1) = 3
        ipar(10) = 2
        RETURN
      ELSE
        DO i = 1, n
          w(i) = rhs(i) - w(i)
        END DO
      END IF
      fpar(11) = fpar(11) + n
      control_state = 4
      CYCLE control_flow
    CASE (4)
      alpha = SQRT(DotProduct(n, w, w))
      fpar(11) = fpar(11) + 2*n
      IF (ipar(7) .EQ. 1 .AND. ipar(3) .NE. 999) THEN
        IF (ABS(ipar(3)) .EQ. 2) THEN
          fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
          fpar(11) = fpar(11) + 2*n
        ELSE
          fpar(4) = fpar(1)*alpha + fpar(2)
        END IF
        fpar(3) = alpha
      END IF
      fpar(5) = alpha
      w(vrn + 1) = alpha
      IF (alpha .EQ. zero .OR. (alpha .LE. fpar(4) .AND. &
        ipar(3) .GE. 0 .AND. ipar(3) .NE. 999)) THEN
        ipar(1) = 0
        fpar(6) = alpha
        control_state = 12
        CYCLE control_flow
      END IF
      alpha = one/alpha
      DO ii = 1, n
        w(ii) = alpha*w(ii)
      END DO
      fpar(11) = fpar(11) + n
      ! request for (1) right preconditioning
      ! (2) matrix vector multiplication
      ! (3) left preconditioning
      control_state = 5
      CYCLE control_flow
    CASE (5)
      k = k + 1
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = k*n - n + 1
        IF (lp) THEN
          ipar(9) = k*n + 1
        ELSE
          ipar(9) = idx + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 6
      CYCLE control_flow
    CASE (6)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = (k - 1)*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = idx + 1
      ELSE
        ipar(9) = 1 + k*n
      END IF
      ipar(10) = 4
      RETURN
    CASE (7)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = k*n + 1
        ipar(10) = 5
        RETURN
      END IF
      ! Modified Gram-Schmidt orthogonalization procedure
      ! temporary pointer 'ptr' is pointing to the current column of the
      ! Hessenberg matrix. 'p2' points to the new basis vector
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ipar(7) = ipar(7) + 1
      ptr = k*(k - 1)/2 + hess
      p2 = ipar(9)
      CALL GramSchmidt(.FALSE., n, n, k + 1, k + 1, fpar(11), w, &
        w(ptr + 1:), ipar(12))
      IF (ipar(12) .EQ. -1 .OR. ipar(12) .EQ. -2) THEN
        ! there is no new column, so use the earlier ones
        DO i = 1, k
          w(ptr + i) = zero
        END DO
        control_state = 9
        CYCLE control_flow
      END IF
      ! apply previous Givens rotations and generate a new one to eliminate
      ! the subdiagonal element.
      p2 = ptr + 1
      DO i = 1, k - 1
        ptr = p2
        p2 = p2 + 1
        alpha = w(ptr)
        c = w(vc + i)
        s = w(vs + i)
        w(ptr) = c*alpha + s*w(p2)
        w(p2) = c*w(p2) - s*alpha
      END DO
      IF (ipar(12) .EQ. -3) THEN
        ! The Krylov subspace contains the exact solution, unless the pivot
        ! is zero up to rounding. Then the matrix is singular.
        i = hess + k*(k - 1)/2
        IF (ABS(w(p2)) .LE. EPSILON(one)*NORM2(w(i + 1:i + k))) THEN
          w(p2) = zero
          control_state = 9
          CYCLE control_flow
        END IF
        ipar(12) = 0
      END IF
      CALL GivensRotation(w(p2), w(p2 + 1), c, s)
      w(vc + k) = c
      w(vs + k) = s
      p2 = vrn + k
      alpha = -s*w(p2)
      w(p2) = c*w(p2)
      w(p2 + 1) = alpha
      ! residual norm at current stage
      fpar(11) = fpar(11) + 6*k + 2
      alpha = ABS(alpha)
      fpar(5) = alpha
      IF (k .LT. m .AND. alpha .NE. zero .AND. .NOT. (ipar(3) .GE. 0 .AND. &
        alpha .LE. fpar(4)) .AND. (ipar(6) .LE. 0 .OR. &
        ipar(7) .LT. ipar(6))) THEN
        control_state = 5
        CYCLE control_flow
      END IF
      ! update the approximate solution, first solve the upper triangular
      ! system, temporary pointer ptr points to the Hessenberg matrix,
      ! p2 points to the right-hand-side (also the solution) of the system.
      control_state = 9
      CYCLE control_flow
    CASE (9)
      ptr = hess + k*(k + 1)/2
      p2 = vrn + k
      IF (w(ptr) .EQ. zero) THEN
        ! if the diagonal elements of the last column is zero, reduce k by 1
        ! so that a smaller triangular system is solved [It should only
        ! happen when the matrix is singular, and at most once!]
        k = k - 1
        IF (k .GT. 0) THEN
          control_state = 9
          CYCLE control_flow
        ELSE
          ipar(1) = -3
          ipar(12) = -4
          control_state = 12
          CYCLE control_flow
        END IF
      END IF
      w(p2) = w(p2)/w(ptr)
      DO i = k - 1, 1, -1
        ptr = ptr - i - 1
        DO ii = 1, i
          w(vrn + ii) = w(vrn + ii) - w(p2)*w(ptr + ii)
        END DO
        p2 = p2 - 1
        w(p2) = w(p2)/w(ptr)
      END DO
      DO ii = 1, n
        w(ii) = w(ii)*w(p2)
      END DO
      DO i = 1, k - 1
        ptr = i*n
        p2 = p2 + 1
        DO ii = 1, n
          w(ii) = w(ii) + w(p2)*w(ptr + ii)
        END DO
      END DO
      fpar(11) = fpar(11) + 2*k*n - n + k*(k + 1)
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = 1
        ipar(9) = idx + 1
        ipar(10) = 6
        RETURN
      END IF
      control_state = 10
      CYCLE control_flow
    CASE (10)
      IF (rp) THEN
        DO i = 1, n
          sol(i) = sol(i) + w(idx + i)
        END DO
      ELSE
        DO i = 1, n
          sol(i) = sol(i) + w(i)
        END DO
      END IF
      fpar(11) = fpar(11) + n
      ! process the complete stopping criteria
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = -1
        ipar(9) = idx + 1
        ipar(10) = 7
        RETURN
      ELSE IF (ipar(3) .LT. 0) THEN
        IF (ipar(7) .LE. m + 1) THEN
          fpar(3) = ABS(w(vrn + 1))
          IF (ipar(3) .EQ. -1) fpar(4) = fpar(1)*fpar(3) + fpar(2)
        END IF
        fpar(6) = ABS(w(vrn + k))
      ELSE
        fpar(6) = fpar(5)
      END IF
      ! do we need to restart ?
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (ipar(12) .NE. 0) THEN
        ipar(1) = -3
        control_state = 12
        CYCLE control_flow
      END IF
      IF ((ipar(7) .LT. ipar(6) .OR. ipar(6) .LE. 0) .AND. &
        fpar(5) .NE. zero .AND. &
        ((ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 0) .OR. &
        (ipar(3) .NE. 999 .AND. fpar(6) .GT. fpar(4)))) THEN
        control_state = 2
        CYCLE control_flow
      END IF
      ! termination, set error code, compute convergence rate
      IF (ipar(1) .GT. 0) THEN
        IF (fpar(5) .EQ. zero) THEN
          ipar(1) = 0
        ELSE IF (ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 1) THEN
          ipar(1) = 0
        ELSE IF (ipar(3) .NE. 999 .AND. fpar(6) .LE. fpar(4)) THEN
          ipar(1) = 0
        ELSE IF (ipar(7) .GE. ipar(6) .AND. ipar(6) .GT. 0) THEN
          ipar(1) = -1
        ELSE
          ipar(1) = -10
        END IF
      END IF
      control_state = 12
      CYCLE control_flow
    CASE (12)
      IF (fpar(3) .NE. zero .AND. fpar(6) .NE. zero .AND. &
        ipar(7) .GT. ipar(13)) THEN
        fpar(7) = LOG10(fpar(3)/fpar(6))/REAL(ipar(7) - ipar(13), DFP)
      ELSE
        fpar(7) = zero
      END IF
      RETURN
    CASE (13)
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE GMRES

!----------------------------------------------------------------------------
!                                                                     DQGMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE DQGMRES
REAL(DFP) :: one
REAL(DFP) :: zero
REAL(DFP) :: deps
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: j
INTEGER(I4B) :: jp1
INTEGER(I4B) :: j0
INTEGER(I4B) :: k
INTEGER(I4B) :: ptrw
INTEGER(I4B) :: ptrv
INTEGER(I4B) :: iv
INTEGER(I4B) :: iw
INTEGER(I4B) :: ic
INTEGER(I4B) :: is
INTEGER(I4B) :: ihm
INTEGER(I4B) :: ihd
INTEGER(I4B) :: lb
INTEGER(I4B) :: ptr
REAL(DFP) :: alpha
REAL(DFP) :: beta
REAL(DFP) :: psi
REAL(DFP) :: c
REAL(DFP) :: s
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp
LOGICAL(LGT) :: full

PARAMETER(one=1.0_DFP, zero=0.0_DFP)
PARAMETER(deps=1.0e-33_DFP)

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run()
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  ii = saved_state%ints(2)
  j = saved_state%ints(3)
  jp1 = saved_state%ints(4)
  j0 = saved_state%ints(5)
  k = saved_state%ints(6)
  ptrw = saved_state%ints(7)
  ptrv = saved_state%ints(8)
  iv = saved_state%ints(9)
  iw = saved_state%ints(10)
  ic = saved_state%ints(11)
  is = saved_state%ints(12)
  ihm = saved_state%ints(13)
  ihd = saved_state%ints(14)
  lb = saved_state%ints(15)
  ptr = saved_state%ints(16)
  alpha = saved_state%reals(1)
  beta = saved_state%reals(2)
  psi = saved_state%reals(3)
  c = saved_state%reals(4)
  s = saved_state%reals(5)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
  full = saved_state%logs(3)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%ints(2) = ii
  saved_state%ints(3) = j
  saved_state%ints(4) = jp1
  saved_state%ints(5) = j0
  saved_state%ints(6) = k
  saved_state%ints(7) = ptrw
  saved_state%ints(8) = ptrv
  saved_state%ints(9) = iv
  saved_state%ints(10) = iw
  saved_state%ints(11) = ic
  saved_state%ints(12) = is
  saved_state%ints(13) = ihm
  saved_state%ints(14) = ihd
  saved_state%ints(15) = lb
  saved_state%ints(16) = ptr
  saved_state%reals(1) = alpha
  saved_state%reals(2) = beta
  saved_state%reals(3) = psi
  saved_state%reals(4) = c
  saved_state%reals(5) = s
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
  saved_state%logs(3) = full
END SUBROUTINE store
SUBROUTINE run()
  INTEGER(I4B) :: control_state
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 2
        CYCLE control_flow
      CASE (2)
        control_state = 3
        CYCLE control_flow
      CASE (3)
        control_state = 5
        CYCLE control_flow
      CASE (4)
        control_state = 6
        CYCLE control_flow
      CASE (5)
        control_state = 7
        CYCLE control_flow
      CASE (6)
        control_state = 8
        CYCLE control_flow
      END SELECT
      ! locations of the work arrays. The arrangement is as follows:
      ! w(1:n) -- temporary storage for the results of the preconditioning
      ! w(iv+1:iw) -- the V's
      ! w(iw+1:ic) -- the W's
      ! w(ic+1:is) -- the COSINEs of the Givens rotations
      ! w(is+1:ihm) -- the SINEs of the Givens rotations
      ! w(ihm+1:ihd) -- the last column of the Hessenberg matrix
      ! w(ihd+1:i) -- the inverse of the diagonals of the Hessenberg matrix
      IF (ipar(5) .LE. 1) THEN
        lb = 16
      ELSE
        lb = ipar(5) + 1
      END IF
      iv = n
      iw = iv + lb*n
      ic = iw + lb*n
      is = ic + lb
      ihm = is + lb
      ihd = ihm + lb
      i = ihd + lb
      ! parameter check, initializations
      full = .FALSE.
      CALL InitiateSolver(ipar, fpar, i, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      ipar(1) = 1
      IF (lp) THEN
        DO ii = 1, n
          w(iv + ii) = sol(ii)
        END DO
        ipar(8) = iv + 1
        ipar(9) = 1
      ELSE
        DO ii = 1, n
          w(ii) = sol(ii)
        END DO
        ipar(8) = 1
        ipar(9) = iv + 1
      END IF
      ipar(10) = 1
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      IF (lp) THEN
        DO i = 1, n
          w(i) = rhs(i) - w(i)
        END DO
        ipar(1) = 3
        ipar(8) = 1
        ipar(9) = iv + 1
        ipar(10) = 2
        RETURN
      ELSE
        DO i = 1, n
          w(iv + i) = rhs(i) - w(iv + i)
        END DO
      END IF
      fpar(11) = fpar(11) + n
      control_state = 3
      CYCLE control_flow
    CASE (3)
      alpha = SQRT(DotProduct(n, w(iv + 1:), w(iv + 1:)))
      fpar(11) = fpar(11) + (n + n)
      IF (ABS(ipar(3)) .EQ. 2) THEN
        fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
        fpar(11) = fpar(11) + 2*n
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(4) = fpar(1)*alpha + fpar(2)
      END IF
      fpar(3) = alpha
      fpar(5) = alpha
      psi = alpha
      IF (alpha .LE. fpar(4)) THEN
        ipar(1) = 0
        fpar(6) = alpha
        control_state = 9
        CYCLE control_flow
      END IF
      alpha = one/alpha
      DO i = 1, n
        w(iv + i) = w(iv + i)*alpha
      END DO
      fpar(11) = fpar(11) + n
      j = 0
      ! iterations start here
      control_state = 4
      CYCLE control_flow
    CASE (4)
      j = j + 1
      IF (j .GT. lb) j = j - lb
      jp1 = j + 1
      IF (jp1 .GT. lb) jp1 = jp1 - lb
      ptrv = iv + (j - 1)*n + 1
      ptrw = iv + (jp1 - 1)*n + 1
      IF (.NOT. full) THEN
        IF (j .GT. jp1) full = .TRUE.
      END IF
      IF (full) THEN
        j0 = jp1 + 1
        IF (j0 .GT. lb) j0 = j0 - lb
      ELSE
        j0 = 1
      END IF
      ! request the caller to perform matrix-vector multiplication and
      ! preconditioning
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = ptrv
        ipar(9) = ptrv + iw - iv
        ipar(10) = 3
        RETURN
      ELSE
        DO i = 0, n - 1
          w(ptrv + iw - iv + i) = w(ptrv + i)
        END DO
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = ptrv
      END IF
      IF (lp) THEN
        ipar(9) = 1
      ELSE
        ipar(9) = ptrw
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = ptrw
        ipar(10) = 5
        RETURN
      END IF
      ! compute the last column of the Hessenberg matrix
      ! modified Gram-schmidt procedure, orthogonalize against (lb-1)
      ! previous vectors
      control_state = 7
      CYCLE control_flow
    CASE (7)
      CONTINUE
      CALL GramSchmidt(full, n, n, lb, jp1, fpar(11), w(iv + 1:), &
        w(ihm + 1:), ipar(12))
      IF (ipar(12) .EQ. -1 .OR. ipar(12) .EQ. -2) THEN
        ipar(1) = -3
        control_state = 9
        CYCLE control_flow
      END IF
      beta = w(ihm + jp1)
      ! incomplete factorization (QR factorization through Givens rotations)
      ! (1) apply previous rotations [(lb-1) of them]
      ! (2) generate a new rotation
      IF (full) THEN
        w(ihm + jp1) = w(ihm + j0)*w(is + jp1)
        w(ihm + j0) = w(ihm + j0)*w(ic + jp1)
      END IF
      i = j0
      DO WHILE (i .NE. j)
        k = i + 1
        IF (k .GT. lb) k = k - lb
        c = w(ic + i)
        s = w(is + i)
        alpha = w(ihm + i)
        w(ihm + i) = c*alpha + s*w(ihm + k)
        w(ihm + k) = c*w(ihm + k) - s*alpha
        i = k
      END DO
      CALL GivensRotation(w(ihm + j), beta, c, s)
      IF (full) THEN
        fpar(11) = fpar(11) + 6*lb
      ELSE
        fpar(11) = fpar(11) + 6*j
      END IF
      ! detect whether diagonal element of this column is zero
      IF (ABS(w(ihm + j)) .LT. deps) THEN
        ipar(1) = -3
        control_state = 9
        CYCLE control_flow
      END IF
      IF (ipar(12) .EQ. -3) THEN
        ! The Krylov subspace contains the exact solution, unless the pivot
        ! is zero up to rounding. Then the matrix is singular.
        IF (ABS(w(ihm + j)) .LE. EPSILON(one)*NORM2(w(ihm + 1:ihm + lb))) THEN
          ipar(1) = -3
          control_state = 9
          CYCLE control_flow
        END IF
        ipar(12) = 0
      END IF
      w(ihd + j) = one/w(ihm + j)
      w(ic + j) = c
      w(is + j) = s
      ! update the W's (the conjugate directions) -- essentially this is one
      ! step of triangular solve.
      ptrw = iw + (j - 1)*n + 1
      IF (full) THEN
        DO i = j + 1, lb
          alpha = -w(ihm + i)*w(ihd + i)
          ptr = iw + (i - 1)*n + 1
          DO ii = 0, n - 1
            w(ptrw + ii) = w(ptrw + ii) + alpha*w(ptr + ii)
          END DO
        END DO
      END IF
      DO i = 1, j - 1
        alpha = -w(ihm + i)*w(ihd + i)
        ptr = iw + (i - 1)*n + 1
        DO ii = 0, n - 1
          w(ptrw + ii) = w(ptrw + ii) + alpha*w(ptr + ii)
        END DO
      END DO
      ! update the solution to the linear system
      alpha = psi*c*w(ihd + j)
      psi = -s*psi
      DO i = 1, n
        sol(i) = sol(i) + alpha*w(ptrw - 1 + i)
      END DO
      IF (full) THEN
        fpar(11) = fpar(11) + lb*(n + n)
      ELSE
        fpar(11) = fpar(11) + j*(n + n)
      END IF
      ! determine whether to continue,
      ! compute the desired error/residual norm
      ipar(7) = ipar(7) + 1
      fpar(5) = ABS(psi)
      ! the solution is exact
      IF (psi .EQ. zero) THEN
        fpar(6) = zero
        control_state = 9
        CYCLE control_flow
      END IF
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = -1
        ipar(9) = 1
        ipar(10) = 6
        RETURN
      END IF
      IF (ipar(3) .LT. 0) THEN
        alpha = ABS(alpha)
        IF (ipar(7) .EQ. 2 .AND. ipar(3) .EQ. -1) THEN
          fpar(3) = alpha*SQRT(DotProduct(n, w(ptrw:), w(ptrw:)))
          fpar(4) = fpar(1)*fpar(3) + fpar(2)
          fpar(6) = fpar(3)
        ELSE
          fpar(6) = alpha*SQRT(DotProduct(n, w(ptrw:), w(ptrw:)))
        END IF
        fpar(11) = fpar(11) + 2*n
      ELSE
        fpar(6) = fpar(5)
      END IF
      IF (ipar(1) .GE. 0 .AND. fpar(6) .GT. fpar(4) .AND. &
        (ipar(6) .LE. 0 .OR. ipar(7) .LT. ipar(6))) THEN
        control_state = 4
        CYCLE control_flow
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      IF (ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 0) THEN
        IF (ipar(6) .LE. 0 .OR. ipar(7) .LT. ipar(6)) THEN
          control_state = 4
          CYCLE control_flow
        END IF
        ipar(1) = -1
      END IF
      ! clean up the iterative solver
      control_state = 9
      CYCLE control_flow
    CASE (9)
      fpar(7) = zero
      IF (fpar(3) .NE. zero .AND. fpar(6) .NE. zero .AND. &
        ipar(7) .GT. ipar(13)) &
        fpar(7) = LOG10(fpar(3)/fpar(6))/REAL(ipar(7) - ipar(13), DFP)
      IF (ipar(1) .GT. 0) THEN
        IF (ipar(3) .EQ. 999 .AND. ipar(11) .NE. 0) THEN
          ipar(1) = 0
        ELSE IF (fpar(6) .LE. fpar(4)) THEN
          ipar(1) = 0
        ELSE IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
          ipar(1) = -1
        ELSE
          ipar(1) = -10
        END IF
      END IF
      RETURN
    CASE (10)
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE DQGMRES

!----------------------------------------------------------------------------
!                                                                      FGMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE FGMRES
REAL(DFP) :: one
REAL(DFP) :: zero
INTEGER(I4B) :: i
INTEGER(I4B) :: ii
INTEGER(I4B) :: idx
INTEGER(I4B) :: iz
INTEGER(I4B) :: k
INTEGER(I4B) :: m
INTEGER(I4B) :: ptr
INTEGER(I4B) :: p2
INTEGER(I4B) :: hess
INTEGER(I4B) :: vc
INTEGER(I4B) :: vs
INTEGER(I4B) :: vrn
REAL(DFP) :: alpha
REAL(DFP) :: c
REAL(DFP) :: s
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp

! the space of the `w' is used as follows:
! >> V: the bases for the Krylov subspace, size n*(m+1);
! >> W: the above bases after (left-)multiplying with the
! right-preconditioner inverse, size m*n;
! >> a temporary vector of size n;
! >> the Hessenberg matrix, only the upper triangular portion
! of the matrix is stored, size (m+1)*m/2 + 1
! >> three vectors, first two are of size m, they are the cosine
! and sine of the Givens rotations, the third one holds the
! residuals, it is of size m+1.
PARAMETER(one=1.0_DFP, zero=0.0_DFP)
! local variables, ptr and p2 are temporary pointers,
! hess points to the Hessenberg matrix,
! vc, vs point to the cosines and sines of the Givens rotations
! vrn points to the vectors of residual norms, more precisely
! the right hand side of the least square problem solved.

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run()
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  i = saved_state%ints(1)
  ii = saved_state%ints(2)
  idx = saved_state%ints(3)
  iz = saved_state%ints(4)
  k = saved_state%ints(5)
  m = saved_state%ints(6)
  ptr = saved_state%ints(7)
  p2 = saved_state%ints(8)
  hess = saved_state%ints(9)
  vc = saved_state%ints(10)
  vs = saved_state%ints(11)
  vrn = saved_state%ints(12)
  alpha = saved_state%reals(1)
  c = saved_state%reals(2)
  s = saved_state%reals(3)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = i
  saved_state%ints(2) = ii
  saved_state%ints(3) = idx
  saved_state%ints(4) = iz
  saved_state%ints(5) = k
  saved_state%ints(6) = m
  saved_state%ints(7) = ptr
  saved_state%ints(8) = p2
  saved_state%ints(9) = hess
  saved_state%ints(10) = vc
  saved_state%ints(11) = vs
  saved_state%ints(12) = vrn
  saved_state%reals(1) = alpha
  saved_state%reals(2) = c
  saved_state%reals(3) = s
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
END SUBROUTINE store
SUBROUTINE run()
  INTEGER(I4B) :: control_state
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 3
        CYCLE control_flow
      CASE (2)
        control_state = 4
        CYCLE control_flow
      CASE (3)
        control_state = 6
        CYCLE control_flow
      CASE (4)
        control_state = 7
        CYCLE control_flow
      CASE (5)
        control_state = 8
        CYCLE control_flow
      CASE (6)
        control_state = 10
        CYCLE control_flow
      END SELECT
      ! initialization
      IF (ipar(5) .LE. 1) THEN
        m = 15
      ELSE
        m = ipar(5)
      END IF
      idx = n*(m + 1)
      iz = idx + n
      hess = iz + n*m
      vc = hess + (m + 1)*m/2 + 1
      vs = vc + m
      vrn = vs + m
      i = vrn + m + 1
      CALL InitiateSolver(ipar, fpar, i, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      ! request for matrix vector multiplication A*x in the initialization
      control_state = 2
      CYCLE control_flow
    CASE (2)
      ipar(1) = 1
      ipar(8) = n + 1
      ipar(9) = 1
      ipar(10) = 1
      k = 0
      DO ii = 1, n
        w(ii + n) = sol(ii)
      END DO
      RETURN
    CASE (3)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      fpar(11) = fpar(11) + n
      IF (lp) THEN
        DO i = 1, n
          w(n + i) = rhs(i) - w(i)
        END DO
        ipar(1) = 3
        ipar(10) = 2
        RETURN
      ELSE
        DO i = 1, n
          w(i) = rhs(i) - w(i)
        END DO
      END IF
      control_state = 4
      CYCLE control_flow
    CASE (4)
      alpha = SQRT(DotProduct(n, w, w))
      fpar(11) = fpar(11) + n + n
      IF (ipar(7) .EQ. 1 .AND. ipar(3) .NE. 999) THEN
        IF (ABS(ipar(3)) .EQ. 2) THEN
          fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
          fpar(11) = fpar(11) + 2*n
        ELSE
          fpar(4) = fpar(1)*alpha + fpar(2)
        END IF
        fpar(3) = alpha
      END IF
      fpar(5) = alpha
      w(vrn + 1) = alpha
      IF (alpha .EQ. zero .OR. (alpha .LE. fpar(4) .AND. &
        ipar(3) .GE. 0 .AND. ipar(3) .NE. 999)) THEN
        ipar(1) = 0
        fpar(6) = alpha
        control_state = 11
        CYCLE control_flow
      END IF
      alpha = one/alpha
      DO ii = 1, n
        w(ii) = w(ii)*alpha
      END DO
      fpar(11) = fpar(11) + n
      ! request for (1) right preconditioning
      ! (2) matrix vector multiplication
      ! (3) left preconditioning
      control_state = 5
      CYCLE control_flow
    CASE (5)
      k = k + 1
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = k*n - n + 1
        ipar(9) = iz + ipar(8)
        ipar(10) = 3
        RETURN
      ELSE
        DO ii = 0, n - 1
          w(iz + k*n - ii) = w(k*n - ii)
        END DO
      END IF
      control_state = 6
      CYCLE control_flow
    CASE (6)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = (k - 1)*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = idx + 1
      ELSE
        ipar(9) = 1 + k*n
      END IF
      ipar(10) = 4
      RETURN
    CASE (7)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = k*n + 1
        ipar(10) = 5
        RETURN
      END IF
      ! Modified Gram-Schmidt orthogonalization procedure
      ! temporary pointer 'ptr' is pointing to the current column of the
      ! Hessenberg matrix. 'p2' points to the new basis vector
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ptr = k*(k - 1)/2 + hess
      p2 = ipar(9)
      ipar(7) = ipar(7) + 1
      CALL GramSchmidt(.FALSE., n, n, k + 1, k + 1, fpar(11), w, &
        w(ptr + 1:), ipar(12))
      IF (ipar(12) .EQ. -1 .OR. ipar(12) .EQ. -2) THEN
        ! there is no new column, so use the earlier ones
        DO i = 1, k
          w(ptr + i) = zero
        END DO
        control_state = 9
        CYCLE control_flow
      END IF
      ! apply previous Givens rotations and generate a new one to eliminate
      ! the subdiagonal element.
      p2 = ptr + 1
      DO i = 1, k - 1
        ptr = p2
        p2 = p2 + 1
        alpha = w(ptr)
        c = w(vc + i)
        s = w(vs + i)
        w(ptr) = c*alpha + s*w(p2)
        w(p2) = c*w(p2) - s*alpha
      END DO
      IF (ipar(12) .EQ. -3) THEN
        ! The Krylov subspace contains the exact solution, unless the pivot
        ! is zero up to rounding. Then the matrix is singular.
        i = hess + k*(k - 1)/2
        IF (ABS(w(p2)) .LE. EPSILON(one)*NORM2(w(i + 1:i + k))) THEN
          w(p2) = zero
          control_state = 9
          CYCLE control_flow
        END IF
        ipar(12) = 0
      END IF
      CALL GivensRotation(w(p2), w(p2 + 1), c, s)
      w(vc + k) = c
      w(vs + k) = s
      p2 = vrn + k
      alpha = -s*w(p2)
      w(p2) = c*w(p2)
      w(p2 + 1) = alpha
      fpar(11) = fpar(11) + 6*k
      ! residual norm at current stage
      alpha = ABS(alpha)
      fpar(5) = alpha
      IF (k .LT. m .AND. alpha .NE. zero .AND. .NOT. (ipar(3) .GE. 0 .AND. &
        alpha .LE. fpar(4)) .AND. (ipar(6) .LE. 0 .OR. &
        ipar(7) .LT. ipar(6))) THEN
        control_state = 5
        CYCLE control_flow
      END IF
      ! update the approximate solution, first solve the upper triangular
      ! system, temporary pointer ptr points to the Hessenberg matrix,
      ! p2 points to the right-hand-side (also the solution) of the system.
      control_state = 9
      CYCLE control_flow
    CASE (9)
      ptr = hess + k*(k + 1)/2
      p2 = vrn + k
      IF (w(ptr) .EQ. zero) THEN
        ! if the diagonal elements of the last column is zero, reduce k by 1
        ! so that a smaller triangular system is solved [It should only
        ! happen when the matrix is singular!]
        k = k - 1
        IF (k .GT. 0) THEN
          control_state = 9
          CYCLE control_flow
        ELSE
          ipar(1) = -3
          ipar(12) = -4
          control_state = 11
          CYCLE control_flow
        END IF
      END IF
      w(p2) = w(p2)/w(ptr)
      DO i = k - 1, 1, -1
        ptr = ptr - i - 1
        DO ii = 1, i
          w(vrn + ii) = w(vrn + ii) - w(p2)*w(ptr + ii)
        END DO
        p2 = p2 - 1
        w(p2) = w(p2)/w(ptr)
      END DO
      DO i = 0, k - 1
        ptr = iz + i*n
        DO ii = 1, n
          sol(ii) = sol(ii) + w(p2)*w(ptr + ii)
        END DO
        p2 = p2 + 1
      END DO
      fpar(11) = fpar(11) + 2*k*n + k*(k + 1)
      ! process the complete stopping criteria
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = -1
        ipar(9) = idx + 1
        ipar(10) = 6
        RETURN
      ELSE IF (ipar(3) .LT. 0) THEN
        IF (ipar(7) .LE. m + 1) THEN
          fpar(3) = ABS(w(vrn + 1))
          IF (ipar(3) .EQ. -1) fpar(4) = fpar(1)*fpar(3) + fpar(2)
        END IF
        fpar(6) = ABS(w(vrn + k))
      ELSE IF (ipar(3) .NE. 999) THEN
        fpar(6) = fpar(5)
      END IF
      ! do we need to restart ?
      control_state = 10
      CYCLE control_flow
    CASE (10)
      IF (ipar(12) .NE. 0) THEN
        ipar(1) = -3
        control_state = 11
        CYCLE control_flow
      END IF
      IF ((ipar(7) .LT. ipar(6) .OR. ipar(6) .LE. 0) .AND. &
        fpar(5) .NE. zero .AND. &
        ((ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 0) .OR. &
        (ipar(3) .NE. 999 .AND. fpar(6) .GT. fpar(4)))) THEN
        control_state = 2
        CYCLE control_flow
      END IF
      ! termination, set error code, compute convergence rate
      IF (ipar(1) .GT. 0) THEN
        IF (fpar(5) .EQ. zero) THEN
          ipar(1) = 0
        ELSE IF (ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 1) THEN
          ipar(1) = 0
        ELSE IF (ipar(3) .NE. 999 .AND. fpar(6) .LE. fpar(4)) THEN
          ipar(1) = 0
        ELSE IF (ipar(7) .GE. ipar(6) .AND. ipar(6) .GT. 0) THEN
          ipar(1) = -1
        ELSE
          ipar(1) = -10
        END IF
      END IF
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (fpar(3) .NE. zero .AND. fpar(6) .NE. zero .AND. &
        ipar(7) .GT. ipar(13)) THEN
        fpar(7) = LOG10(fpar(3)/fpar(6))/REAL(ipar(7) - ipar(13), DFP)
      ELSE
        fpar(7) = zero
      END IF
      RETURN
    CASE (12)
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE FGMRES

!----------------------------------------------------------------------------
!                                                                   BiCGPivot
!----------------------------------------------------------------------------

MODULE PROCEDURE BiCGPivot
REAL(DFP) :: one
REAL(DFP) :: zero
REAL(DFP) :: t
REAL(DFP) :: ss
REAL(DFP) :: res
REAL(DFP) :: beta
REAL(DFP) :: ss1
REAL(DFP) :: delta
REAL(DFP) :: x
REAL(DFP) :: zeta
REAL(DFP) :: umm
INTEGER(I4B) :: k
INTEGER(I4B) :: j
INTEGER(I4B) :: i
INTEGER(I4B) :: i2
INTEGER(I4B) :: ip2
INTEGER(I4B) :: ju
INTEGER(I4B) :: lb
INTEGER(I4B) :: lbm1
INTEGER(I4B) :: np
INTEGER(I4B) :: indp
LOGICAL(LGT) :: lp
LOGICAL(LGT) :: rp
LOGICAL(LGT) :: full
LOGICAL(LGT) :: perm(3)
REAL(DFP) :: ypiv(3)
REAL(DFP) :: u(3)
REAL(DFP) :: usav(3)

! nfail and rtrue belong to TestResidual
INTEGER(I4B) :: nfail
REAL(DFP) :: rtrue

! work space:
! y     = w(:,1) a temporary storage used for various operations
! z     = w(:,2) a work vector of length n.
! v     = w(:,3:4) size n x 2
! w     = w(:,5:6) size n x 2
! p     = w(:,7:9) work array of dimension n x 3
! del x = w(:,10)  accumulation of the changes in solution
! tmp   = w(:,11)  a temporary vector used to hold intermediate result of
!   preconditioning, etc.
PARAMETER(one=1.0_DFP, zero=0.0_DFP)

! State that must survive between reverse-communication calls lives
! in the caller-owned `state`, or in `shared` when it is absent.
TYPE(SolverState_), SAVE :: shared
IF (PRESENT(state)) THEN
  CALL load(state)
ELSE
  CALL load(shared)
END IF
CALL run(w)
IF (PRESENT(state)) THEN
  CALL store(state)
ELSE
  CALL store(shared)
END IF
CONTAINS
SUBROUTINE load(saved_state)
  TYPE(SolverState_), INTENT(IN) :: saved_state
  k = saved_state%ints(1)
  j = saved_state%ints(2)
  i = saved_state%ints(3)
  i2 = saved_state%ints(4)
  ip2 = saved_state%ints(5)
  ju = saved_state%ints(6)
  lb = saved_state%ints(7)
  lbm1 = saved_state%ints(8)
  np = saved_state%ints(9)
  indp = saved_state%ints(10)
  t = saved_state%reals(1)
  ss = saved_state%reals(2)
  res = saved_state%reals(3)
  beta = saved_state%reals(4)
  ss1 = saved_state%reals(5)
  delta = saved_state%reals(6)
  x = saved_state%reals(7)
  zeta = saved_state%reals(8)
  umm = saved_state%reals(9)
  ypiv = saved_state%reals(10:12)
  u = saved_state%reals(13:15)
  usav = saved_state%reals(16:18)
  lp = saved_state%logs(1)
  rp = saved_state%logs(2)
  full = saved_state%logs(3)
  perm = saved_state%logs(4:6)
  nfail = saved_state%ints(11)
  rtrue = saved_state%reals(19)
END SUBROUTINE load
SUBROUTINE store(saved_state)
  TYPE(SolverState_), INTENT(INOUT) :: saved_state
  saved_state%ints(1) = k
  saved_state%ints(2) = j
  saved_state%ints(3) = i
  saved_state%ints(4) = i2
  saved_state%ints(5) = ip2
  saved_state%ints(6) = ju
  saved_state%ints(7) = lb
  saved_state%ints(8) = lbm1
  saved_state%ints(9) = np
  saved_state%ints(10) = indp
  saved_state%reals(1) = t
  saved_state%reals(2) = ss
  saved_state%reals(3) = res
  saved_state%reals(4) = beta
  saved_state%reals(5) = ss1
  saved_state%reals(6) = delta
  saved_state%reals(7) = x
  saved_state%reals(8) = zeta
  saved_state%reals(9) = umm
  saved_state%reals(10:12) = ypiv
  saved_state%reals(13:15) = u
  saved_state%reals(16:18) = usav
  saved_state%logs(1) = lp
  saved_state%logs(2) = rp
  saved_state%logs(3) = full
  saved_state%logs(4:6) = perm
  saved_state%ints(11) = nfail
  saved_state%reals(19) = rtrue
END SUBROUTINE store
SUBROUTINE run(w)
  ! the work array, as 11 vectors of size n
  REAL(DFP), INTENT(INOUT) :: w(n, 11)
  INTEGER(I4B) :: control_state
  ! true if fpar(5) is the norm of b - A x for the present sol
  LOGICAL(LGT) :: isChecked
  ! Explicit execution states preserve the resumable control flow.
  control_state = 1
  isChecked = .FALSE.
  control_flow: DO
    SELECT CASE (control_state)
    CASE (1)
      IF (ipar(1) .LE. 0) ipar(10) = 0
      SELECT CASE (ipar(10))
      CASE (1)
        control_state = 2
        CYCLE control_flow
      CASE (2)
        control_state = 3
        CYCLE control_flow
      CASE (3)
        control_state = 5
        CYCLE control_flow
      CASE (4)
        control_state = 6
        CYCLE control_flow
      CASE (5)
        control_state = 7
        CYCLE control_flow
      CASE (6)
        control_state = 8
        CYCLE control_flow
      CASE (7)
        control_state = 9
        CYCLE control_flow
      CASE (8)
        control_state = 10
        CYCLE control_flow
      CASE (9)
        control_state = 14
        CYCLE control_flow
      CASE (10)
        control_state = 16
        CYCLE control_flow
      END SELECT
      ! initialization, parameter checking, clear the work arrays
      CALL InitiateSolver(ipar, fpar, 11*n, 1, lp, rp, w)
      IF (ipar(1) .LT. 0) RETURN
      control_state = 17
      CYCLE control_flow
    CASE (17)
      perm(1) = .FALSE.
      perm(2) = .FALSE.
      perm(3) = .FALSE.
      usav(1) = zero
      usav(2) = zero
      usav(3) = zero
      ypiv(1) = zero
      ypiv(2) = zero
      ypiv(3) = zero
      ! initialize constants for outer loop :
      lb = 3
      lbm1 = 2
      ! compute the residual of sol and its norm
      ipar(1) = 1
      ipar(8) = 1
      ipar(9) = 1 + n
      DO i = 1, n
        w(i, 1) = sol(i)
      END DO
      ipar(10) = 1
      RETURN
    CASE (2)
      ipar(7) = ipar(7) + 1
      ipar(13) = ipar(13) + 1
      IF (lp) THEN
        DO i = 1, n
          w(i, 1) = rhs(i) - w(i, 2)
        END DO
        ipar(1) = 3
        ipar(8) = 1
        ipar(9) = n + n + 1
        ipar(10) = 2
        RETURN
      ELSE
        DO i = 1, n
          w(i, 3) = rhs(i) - w(i, 2)
        END DO
      END IF
      fpar(11) = fpar(11) + n
      control_state = 3
      CYCLE control_flow
    CASE (3)
      fpar(5) = SQRT(DotProduct(n, w(:, 3), w(:, 3)))
      fpar(11) = fpar(11) + n + n
      fpar(7) = fpar(5)
      zeta = fpar(5)
      IF (ipar(13) .GT. 1) THEN
        CALL TestResidual(ipar, fpar, nfail, rtrue, isChecked)
      ELSE
        nfail = 0
        rtrue = fpar(5)
        fpar(3) = fpar(5)
        IF (ABS(ipar(3)) .EQ. 2) THEN
          fpar(4) = fpar(1)*SQRT(DotProduct(n, rhs, rhs)) + fpar(2)
          fpar(11) = fpar(11) + 2*n
        ELSE IF (ipar(3) .NE. 999) THEN
          fpar(4) = fpar(1)*zeta + fpar(2)
        END IF
        IF (fpar(5) .EQ. 0.0_DFP .OR. &
          (ipar(3) .GE. 0 .AND. fpar(5) .LE. fpar(4))) THEN
          fpar(6) = fpar(5)
          isChecked = .TRUE.
        END IF
      END IF
      IF (isChecked) THEN
        control_state = 16
        CYCLE control_flow
      END IF
      ! normalize first arnoldi vector
      t = one/zeta
      DO k = 1, n
        w(k, 3) = w(k, 3)*t
        w(k, 5) = w(k, 3)
      END DO
      fpar(11) = fpar(11) + n
      ! initialize constants for main loop
      beta = zero
      delta = zero
      i2 = 1
      indp = 0
      i = 0
      ! main loop: i = index of the loop.
      control_state = 4
      CYCLE control_flow
    CASE (4)
      i = i + 1
      IF (rp) THEN
        ipar(1) = 5
        ipar(8) = (1 + i2)*n + 1
        IF (lp) THEN
          ipar(9) = 1
        ELSE
          ipar(9) = 10*n + 1
        END IF
        ipar(10) = 3
        RETURN
      END IF
      control_state = 5
      CYCLE control_flow
    CASE (5)
      ipar(1) = 1
      IF (rp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = (1 + i2)*n + 1
      END IF
      IF (lp) THEN
        ipar(9) = 10*n + 1
      ELSE
        ipar(9) = 1
      END IF
      ipar(10) = 4
      RETURN
    CASE (6)
      IF (lp) THEN
        ipar(1) = 3
        ipar(8) = ipar(9)
        ipar(9) = 1
        ipar(10) = 5
        RETURN
      END IF
      ! A^t * x
      control_state = 7
      CYCLE control_flow
    CASE (7)
      ipar(7) = ipar(7) + 1
      IF (lp) THEN
        ipar(1) = 4
        ipar(8) = (3 + i2)*n + 1
        IF (rp) THEN
          ipar(9) = n + 1
        ELSE
          ipar(9) = 10*n + 1
        END IF
        ipar(10) = 6
        RETURN
      END IF
      control_state = 8
      CYCLE control_flow
    CASE (8)
      ipar(1) = 2
      IF (lp) THEN
        ipar(8) = ipar(9)
      ELSE
        ipar(8) = (3 + i2)*n + 1
      END IF
      IF (rp) THEN
        ipar(9) = 10*n + 1
      ELSE
        ipar(9) = n + 1
      END IF
      ipar(10) = 7
      RETURN
    CASE (9)
      IF (rp) THEN
        ipar(1) = 6
        ipar(8) = ipar(9)
        ipar(9) = n + 1
        ipar(10) = 8
        RETURN
      END IF
      ! orthogonalize current v against previous v's and
      ! determine relevant part of i-th column of u(.,.) the
      ! upper triangular matrix
      control_state = 10
      CYCLE control_flow
    CASE (10)
      ipar(7) = ipar(7) + 1
      u(1) = zero
      ju = 1
      k = i2
      IF (i .LE. lbm1) ju = 0
      IF (i .LT. lb) k = 0
      control_state = 11
      CYCLE control_flow
    CASE (11)
      IF (k .EQ. lbm1) k = 0
      k = k + 1
      IF (k .NE. i2) THEN
        ss = delta
        ss1 = beta
        ju = ju + 1
        u(ju) = ss
      ELSE
        ss = DotProduct(n, w(:, 1), w(:, 4 + k))
        fpar(11) = fpar(11) + 2*n
        ss1 = ss
        ju = ju + 1
        u(ju) = ss
      END IF
      DO j = 1, n
        w(j, 1) = w(j, 1) - ss*w(j, k + 2)
        w(j, 2) = w(j, 2) - ss1*w(j, k + 4)
      END DO
      fpar(11) = fpar(11) + 4*n
      IF (k .NE. i2) THEN
        control_state = 11
        CYCLE control_flow
      END IF
      t = DotProduct(n, w(:, 2), w(:, 1))
      beta = SQRT(ABS(t))
      IF (IsBreakdown(t, ipar)) THEN
        ! The next vector does not exist. Finish this step with the size of
        ! the vector that remains, if the pivot is not zero.
        IF (ipar(1) .EQ. -9) THEN
          control_state = 15
          CYCLE control_flow
        END IF
        res = SQRT(DotProduct(n, w(:, 1), w(:, 1)))
      ELSE
        delta = t/beta
        ss = one/beta
        ss1 = one/delta
      END IF
      ! normalize and insert new vectors
      ip2 = i2
      IF (i2 .EQ. lbm1) i2 = 0
      i2 = i2 + 1
      IF (ipar(1) .GE. 0) THEN
        DO j = 1, n
          w(j, i2 + 2) = w(j, 1)*ss
          w(j, i2 + 4) = w(j, 2)*ss1
        END DO
        fpar(11) = fpar(11) + 4*n
      END IF
      ! now compute the coefficients u(k) of the last
      ! column of the  l . u  factorization of h .
      np = min0(i, lb)
      full = (i .GE. lb)
      CALL UpdateLU(np, umm, beta, ypiv, u, perm, full)
      ! update conjugate directions and solution
      DO k = 1, n
        w(k, 1) = w(k, ip2 + 2)
      END DO
      CALL UpdateDirection(n, w(1, 7), np, lb, indp, w(:, 1), u, usav, &
        fpar(11))
      IF (i .EQ. 1) THEN
        control_state = 12
        CYCLE control_flow
      END IF
      j = np - 1
      IF (full) j = j - 1
      IF (.NOT. perm(j)) zeta = -zeta*ypiv(j)
      control_state = 12
      CYCLE control_flow
    CASE (12)
      IF (ipar(1) .LT. 0) THEN
        IF (ABS(umm) .GT. EPSILON(one)*MAXVAL(ABS(u(1:np)))) THEN
          x = zeta/umm
          DO k = 1, n
            w(k, 10) = w(k, 10) + x*w(k, 1)
          END DO
          fpar(11) = fpar(11) + 2*n
          fpar(5) = ABS(x)*res
          fpar(6) = fpar(5)
        END IF
        control_state = 15
        CYCLE control_flow
      END IF
      x = zeta/u(np)
      IF (perm(np)) THEN
        control_state = 13
        CYCLE control_flow
      END IF
      DO k = 1, n
        w(k, 10) = w(k, 10) + x*w(k, 1)
      END DO
      fpar(11) = fpar(11) + 2*n
      control_state = 13
      CYCLE control_flow
    CASE (13)
      IF (ipar(3) .EQ. 999) THEN
        ipar(1) = 10
        ipar(8) = 9*n + 1
        ipar(9) = 10*n + 1
        ipar(10) = 9
        RETURN
      END IF
      res = ABS(beta*zeta/umm)
      fpar(5) = res*SQRT(DotProduct(n, w(:, i2 + 2), w(:, i2 + 2)))
      fpar(11) = fpar(11) + 2*n
      IF (ipar(3) .LT. 0) THEN
        fpar(6) = ABS(x)*SQRT(DotProduct(n, w(:, 1), w(:, 1)))
        fpar(11) = fpar(11) + 2*n
        IF (ipar(7) .LE. 3) THEN
          fpar(3) = fpar(6)
          IF (ipar(3) .EQ. -1) THEN
            fpar(4) = fpar(1)*fpar(3) + fpar(2)
          END IF
        END IF
      ELSE
        fpar(6) = fpar(5)
      END IF
      ! convergence test
      control_state = 14
      CYCLE control_flow
    CASE (14)
      IF (ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 0) THEN
        IF (ipar(6) .LE. 0 .OR. ipar(7) .LT. ipar(6)) THEN
          control_state = 4
          CYCLE control_flow
        END IF
        ipar(1) = -1
      ELSE IF (fpar(6) .GT. fpar(4) .AND. (ipar(6) .GT. ipar(7) .OR. &
        ipar(6) .LE. 0)) THEN
        control_state = 4
        CYCLE control_flow
      END IF
      ! here the fact that the last step is different is accounted for.
      ! This step does not exist if the pivot is zero up to rounding.
      IF (.NOT. perm(np) .OR. &
        ABS(umm) .LE. EPSILON(one)*MAXVAL(ABS(u(1:np)))) THEN
        control_state = 15
        CYCLE control_flow
      END IF
      x = zeta/umm
      DO k = 1, n
        w(k, 10) = w(k, 10) + x*w(k, 1)
      END DO
      fpar(11) = fpar(11) + 2*n
      ! right preconditioning and clean-up jobs
      control_state = 15
      CYCLE control_flow
    CASE (15)
      IF (rp) THEN
        IF (ipar(1) .LT. 0) ipar(12) = ipar(1)
        ipar(1) = 5
        ipar(8) = 9*n + 1
        ipar(9) = ipar(8) + n
        ipar(10) = 10
        RETURN
      END IF
      control_state = 16
      CYCLE control_flow
    CASE (16)
      IF (rp) THEN
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 11))
      ELSE
        CALL FinalizeSolver(n, ipar, fpar, sol, w(1, 10))
      END IF
      IF (NeedsCheck(ipar, isChecked)) THEN
        ! compute b - A x for the new sol, and go on from there if necessary
        w(:, 11) = 0.0_DFP
        w(:, 10) = 0.0_DFP
        ipar(11) = 0
        control_state = 17
        CYCLE control_flow
      END IF
      RETURN
    END SELECT
  END DO control_flow
END SUBROUTINE run
END PROCEDURE BiCGPivot

!----------------------------------------------------------------------------
!                                                                    UpdateLU
!----------------------------------------------------------------------------

MODULE PROCEDURE UpdateLU
REAL(DFP) :: x
REAL(DFP) :: xpiv
LOGICAL(LGT) :: perm
INTEGER(I4B) :: k
INTEGER(I4B) :: npm1

! performs implicitly one step of the lu factorization of a
! banded hessenberg matrix.
npm1 = 0
IF (np .GT. 1) THEN
  npm1 = np - 1
  DO k = 1, npm1
    IF (permut(k)) THEN
      x = u(k)
      u(k) = u(k + 1)
      u(k + 1) = x
    END IF
    u(k + 1) = u(k + 1) - ypiv(k)*u(k)
  END DO
END IF
umm = u(np)
perm = (beta .GT. ABS(umm))
IF (perm) THEN
  xpiv = umm/beta
  u(np) = beta
ELSE
  xpiv = beta/umm
END IF
permut(np) = perm
ypiv(np) = xpiv
IF (.NOT. full) RETURN
DO k = 1, npm1
  ypiv(k) = ypiv(k + 1)
  permut(k) = permut(k + 1)
END DO
RETURN
END PROCEDURE UpdateLU

!----------------------------------------------------------------------------
!                                                             UpdateDirection
!----------------------------------------------------------------------------

MODULE PROCEDURE UpdateDirection
REAL(DFP) :: x
INTEGER(I4B) :: k
INTEGER(I4B) :: npm1
INTEGER(I4B) :: j
INTEGER(I4B) :: ju
REAL(DFP) :: zero

! updates the conjugate directions p given the upper part of the
! banded upper triangular matrix u.  u contains the non zero
! elements of the column of the triangular matrix..
PARAMETER(zero=0.0_DFP)
npm1 = np - 1
skip_to_12_3: BLOCK
  IF (np .LE. 1) THEN
    EXIT skip_to_12_3
  END IF
  j = indp
  ju = npm1
  repeat_from_10_2: DO
    IF (j .LE. 0) j = lbp
    x = u(ju)/usav(j)
    skip_to_115_1: BLOCK
      IF (x .EQ. zero) THEN
        EXIT skip_to_115_1
      END IF
      DO k = 1, n
        y(k) = y(k) - x*p(k, j)
      END DO
      flops = flops + 2*n
    END BLOCK skip_to_115_1
    j = j - 1
    ju = ju - 1
    IF (ju .GE. 1) THEN
      CYCLE repeat_from_10_2
    END IF
    EXIT repeat_from_10_2
  END DO repeat_from_10_2
END BLOCK skip_to_12_3
indp = indp + 1
IF (indp .GT. lbp) indp = 1
usav(indp) = u(np)
DO k = 1, n
  p(k, indp) = y(k)
END DO
RETURN
END PROCEDURE UpdateDirection

!----------------------------------------------------------------------------
!                                                              GivensRotation
!----------------------------------------------------------------------------

MODULE PROCEDURE GivensRotation
REAL(DFP) :: t
REAL(DFP) :: one
REAL(DFP) :: zero

! Given x and y, this subroutine generates a Givens' rotation c, s.
! And apply the rotation on (x,y) ==> (sqrt(x**2 + y**2), 0).
! (See P 202 of "matrix computation" by Golub and van Loan.)
PARAMETER(zero=0.0_DFP, one=1.0_DFP)
IF (x .EQ. zero .AND. y .EQ. zero) THEN
  c = one
  s = zero
ELSE IF (ABS(y) .GT. ABS(x)) THEN
  t = x/y
  x = SQRT(one + t*t)
  s = SIGN(one/x, y)
  c = t*s
ELSE IF (ABS(y) .LE. ABS(x)) THEN
  t = y/x
  y = SQRT(one + t*t)
  c = SIGN(one/y, x)
  s = t*c
ELSE
  ! X or Y must be an invalid floating-point number, set both to zero
  x = zero
  y = zero
  c = one
  s = zero
END IF
x = ABS(x*y)
RETURN
END PROCEDURE GivensRotation

!----------------------------------------------------------------------------
!                                                                 IsConverged
!----------------------------------------------------------------------------

MODULE PROCEDURE IsConverged

! function for determining the stopping criteria. return value of
! true if the stopping criteria are satisfied.
IF (ipar(11) .EQ. 1) THEN
  IsConverged = .TRUE.
ELSE
  IsConverged = .FALSE.
END IF
IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
  ipar(1) = -1
  IsConverged = .TRUE.
END IF
IF (IsConverged) RETURN
! computes errors
fpar(5) = SQRT(DotProduct(n, r, r))
fpar(11) = fpar(11) + 2*n
IF (ipar(3) .LT. 0) THEN
  ! compute the change in the solution vector
  fpar(6) = ABS(sx)*SQRT(DotProduct(n, delx, delx))
  fpar(11) = fpar(11) + 2*n
  IF (ipar(7) .LT. mvpi + mvpi + 1) THEN
    ! if this is the end of the first iteration, set fpar(3:4)
    fpar(3) = fpar(6)
    IF (ipar(3) .EQ. -1) THEN
      fpar(4) = fpar(1)*fpar(3) + fpar(2)
    END IF
  END IF
ELSE
  fpar(6) = fpar(5)
END IF
! .. the test is struct this way so that when the value in fpar(6)
! is not a valid number, IsConverged is set to .true.
IF (fpar(6) .GT. fpar(4)) THEN
  IsConverged = .FALSE.
  ipar(11) = 0
ELSE
  IsConverged = .TRUE.
  ipar(11) = 1
END IF
RETURN
END PROCEDURE IsConverged

!----------------------------------------------------------------------------
!                                                              FinalizeSolver
!----------------------------------------------------------------------------

MODULE PROCEDURE FinalizeSolver
INTEGER(I4B) :: i
REAL(DFP) :: zero
LOGICAL(LGT) :: converged

! Some common operations required before terminating the CG routines
PARAMETER(zero=0.0_DFP)
converged = fpar(5) .EQ. zero .OR. ((ipar(3) .EQ. 1 .OR. ipar(3) .EQ. 2) &
  .AND. fpar(5) .LE. fpar(4))
IF (ipar(12) .NE. 0) THEN
  ipar(1) = ipar(12)
  ! the method broke down because the solution is good enough
  IF (ipar(12) .EQ. -3 .AND. converged) THEN
    ipar(1) = 0
    ipar(12) = 0
  END IF
ELSE IF (ipar(1) .EQ. -3 .AND. converged) THEN
  ipar(1) = 0
ELSE IF (ipar(1) .GT. 0) THEN
  IF ((ipar(3) .EQ. 999 .AND. ipar(11) .EQ. 1) .OR. fpar(6) .LE. fpar(4)) THEN
    ipar(1) = 0
  ELSE IF (ipar(7) .GE. ipar(6) .AND. ipar(6) .GT. 0) THEN
    ipar(1) = -1
  ELSE
    ipar(1) = -10
  END IF
END IF
IF (fpar(3) .GT. zero .AND. fpar(6) .GT. zero .AND. &
  ipar(7) .GT. ipar(13)) THEN
  fpar(7) = LOG10(fpar(3)/fpar(6))/REAL(ipar(7) - ipar(13), DFP)
ELSE
  fpar(7) = zero
END IF
DO i = 1, n
  sol(i) = sol(i) + delx(i)
END DO
RETURN
END PROCEDURE FinalizeSolver

!----------------------------------------------------------------------------
!                                                                  NeedsCheck
!----------------------------------------------------------------------------

! The recurrence of the residual can have large rounding errors. So if a
! solver converged, it must compute b - A x before it reports success. This
! needs a test that compares the norm of the residual with fpar(4).
PURE FUNCTION NeedsCheck(ipar, isChecked) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ipar(16)
  LOGICAL(LGT), INTENT(IN) :: isChecked
  !! true if the solver already computed the residual of sol
  LOGICAL(LGT) :: ans

  ans = ipar(1) .EQ. 0 .AND. .NOT. isChecked .AND. &
        (ipar(3) .EQ. 1 .OR. ipar(3) .EQ. 2)
END FUNCTION NeedsCheck

!----------------------------------------------------------------------------
!                                                                TestResidual
!----------------------------------------------------------------------------

! fpar(5) is the norm of the computed residual b - A x. Stop if it is small
! enough, or if the solver cannot make it smaller. Otherwise, the solver
! starts again from sol.
PURE SUBROUTINE TestResidual(ipar, fpar, nfail, rtrue, isdone)
  INTEGER(I4B), INTENT(INOUT) :: ipar(16)
  REAL(DFP), INTENT(INOUT) :: fpar(16)
  INTEGER(I4B), INTENT(INOUT) :: nfail
  !! number of checks in a row that did not halve the norm
  REAL(DFP), INTENT(INOUT) :: rtrue
  !! smallest norm of a computed residual
  LOGICAL(LGT), INTENT(OUT) :: isdone

  INTEGER(I4B), PARAMETER :: maxFail = 5

  fpar(6) = fpar(5)
  ! also true if the norm is not a number
  isdone = .NOT. fpar(5) .GT. fpar(4)
  IF (isdone) RETURN

  nfail = nfail + 1
  IF (fpar(5) .LT. 0.5_DFP*rtrue) nfail = 0
  rtrue = MIN(rtrue, fpar(5))

  IF (ipar(6) .GT. 0 .AND. ipar(7) .GE. ipar(6)) THEN
    ipar(1) = -1
    isdone = .TRUE.
  ELSE IF (nfail .GE. maxFail) THEN
    ! the limit is too small for the rounding errors of A x
    ipar(1) = -10
    isdone = .TRUE.
  END IF
END SUBROUTINE TestResidual

!----------------------------------------------------------------------------
!                                                                 IsBreakdown
!----------------------------------------------------------------------------

MODULE PROCEDURE IsBreakdown
REAL(DFP) :: beta
REAL(DFP) :: zero
REAL(DFP) :: one

! test whether alpha is zero or an abnormal number, if yes,
! this routine will return .true.
! If alpha == 0, ipar(1) = -3,
! if alpha is an abnormal number, ipar(1) = -9.
PARAMETER(zero=0.0_DFP, one=1.0_DFP)
IsBreakdown = .FALSE.
IF (alpha .GT. zero) THEN
  beta = one/alpha
  IF (.NOT. beta .GT. zero) THEN
    IsBreakdown = .TRUE.
    ipar(1) = -9
  END IF
ELSE IF (alpha .LT. zero) THEN
  beta = one/alpha
  IF (.NOT. beta .LT. zero) THEN
    IsBreakdown = .TRUE.
    ipar(1) = -9
  END IF
ELSE IF (alpha .EQ. zero) THEN
  IsBreakdown = .TRUE.
  ipar(1) = -3
ELSE
  IsBreakdown = .TRUE.
  ipar(1) = -9
END IF
RETURN
END PROCEDURE IsBreakdown

!----------------------------------------------------------------------------
!                                                              InitiateSolver
!----------------------------------------------------------------------------

MODULE PROCEDURE InitiateSolver
INTEGER(I4B) :: i
REAL(DFP) :: zero
REAL(DFP) :: one

! some common initializations for the iterative solvers
PARAMETER(zero=0.0_DFP, one=1.0_DFP)
! ipar(1) = -2: the work array is too small
IF (ipar(4) .LT. wksize) THEN
  ipar(1) = -2
  ipar(4) = wksize
  RETURN
END IF
IF (ipar(2) .GT. 2) THEN
  lp = .TRUE.
  rp = .TRUE.
ELSE IF (ipar(2) .EQ. 2) THEN
  lp = .FALSE.
  rp = .TRUE.
ELSE IF (ipar(2) .EQ. 1) THEN
  lp = .TRUE.
  rp = .FALSE.
ELSE
  lp = .FALSE.
  rp = .FALSE.
END IF
IF (ipar(3) .EQ. 0) ipar(3) = dsc
! .. clear the ipar elements used
ipar(7) = 0
ipar(8) = 0
ipar(9) = 0
ipar(10) = 0
ipar(11) = 0
ipar(12) = 0
ipar(13) = 0
! fpar(1) must be between (0, 1), fpar(2) must be positive,
! fpar(1) and fpar(2) can NOT both be zero
! Normally returns ipar(1) = -4 to indicate any of above error
IF (fpar(1) .LT. zero .OR. fpar(1) .GE. one .OR. fpar(2) .LT. zero .OR. &
  (fpar(1) .EQ. zero .AND. fpar(2) .EQ. zero)) THEN
  IF (ipar(1) .EQ. 0) THEN
    ipar(1) = -4
    RETURN
  ELSE
    fpar(1) = 1.0e-6_DFP
    fpar(2) = 1.0e-16_DFP
  END IF
END IF
! .. clear the fpar elements
DO i = 3, 10
  fpar(i) = zero
END DO
IF (fpar(11) .LT. zero) fpar(11) = zero
! .. clear the used portion of the work array to zero
DO i = 1, wksize
  wk(i) = zero
END DO
RETURN
END PROCEDURE InitiateSolver

!----------------------------------------------------------------------------
!                                                                 GramSchmidt
!----------------------------------------------------------------------------

MODULE PROCEDURE GramSchmidt
INTEGER(I4B) :: i
INTEGER(I4B) :: k
REAL(DFP) :: nrm0
REAL(DFP) :: nrm1
REAL(DFP) :: fct
REAL(DFP) :: thr
REAL(DFP) :: zero
REAL(DFP) :: one
REAL(DFP) :: reorth

! GramSchmidt  -- Modified Gram-Schmidt procedure with Selective Re-
! Orthogonalization
! The ind'th vector of VEC is orthogonalized against the rest of
! the vectors.
! The test for performing re-orthogonalization is performed for
! each individual vector. If the cosine between the two vectors
! is greater than 0.99 (REORTH = 0.99**2), re-orthogonalization is
! performed. The norm of the 'new' vector is kept in variable NRM0,
! and updated after operating with each vector.
! full   -- .true. if it is necessary to orthogonalize the ind'th
! against all the vectors vec(:,1:ind-1), vec(:,ind+2:m)
! .false. only orthogonalize against vec(:,1:ind-1)
! lda    -- the leading dimension of VEC
! n      -- length of the vector in VEC
! m      -- number of vectors can be stored in VEC
! ind    -- index to the vector to be changed
! ops    -- operation counts
! vec    -- vector of LDA X M storing the vectors
! hh     -- coefficient of the orthogonalization
! ierr   -- error code
! 0 : successful return
! -1: zero input vector
! -2: input vector contains abnormal numbers
! -3: input vector is a linear combination of others
! compute the norm of the input vector
PARAMETER(zero=0.0_DFP, one=1.0_DFP, reorth=0.98_DFP)
nrm0 = DotProduct(n, vec(:, ind), vec(:, ind))
ops = ops + n + n
thr = nrm0*reorth
IF (nrm0 .LE. zero) THEN
  ierr = -1
  RETURN
ELSE IF (nrm0 .GT. zero .AND. one/nrm0 .GT. zero) THEN
  ierr = 0
ELSE
  ierr = -2
  RETURN
END IF
! Modified Gram-Schmidt loop
IF (full) THEN
  DO i = ind + 1, m
    fct = DotProduct(n, vec(:, ind), vec(:, i))
    hh(i) = fct
    DO k = 1, n
      vec(k, ind) = vec(k, ind) - fct*vec(k, i)
    END DO
    ops = ops + 4*n + 2
    IF (fct*fct .GT. thr) THEN
      fct = DotProduct(n, vec(:, ind), vec(:, i))
      hh(i) = hh(i) + fct
      DO k = 1, n
        vec(k, ind) = vec(k, ind) - fct*vec(k, i)
      END DO
      ops = ops + 4*n + 1
    END IF
    nrm0 = nrm0 - hh(i)*hh(i)
    IF (nrm0 .LT. zero) nrm0 = zero
    thr = nrm0*reorth
  END DO
END IF
DO i = 1, ind - 1
  fct = DotProduct(n, vec(:, ind), vec(:, i))
  hh(i) = fct
  DO k = 1, n
    vec(k, ind) = vec(k, ind) - fct*vec(k, i)
  END DO
  ops = ops + 4*n + 2
  IF (fct*fct .GT. thr) THEN
    fct = DotProduct(n, vec(:, ind), vec(:, i))
    hh(i) = hh(i) + fct
    DO k = 1, n
      vec(k, ind) = vec(k, ind) - fct*vec(k, i)
    END DO
    ops = ops + 4*n + 1
  END IF
  nrm0 = nrm0 - hh(i)*hh(i)
  IF (nrm0 .LT. zero) nrm0 = zero
  thr = nrm0*reorth
END DO
! test the resulting vector
nrm1 = SQRT(DotProduct(n, vec(:, ind), vec(:, ind)))
ops = ops + n + n
hh(ind) = nrm1
IF (nrm1 .LE. zero) THEN
  ierr = -3
  RETURN
END IF
! scale the resulting vector
fct = one/nrm1
DO k = 1, n
  vec(k, ind) = vec(k, ind)*fct
END DO
ops = ops + n + 1
ierr = 0
RETURN
END PROCEDURE GramSchmidt

!----------------------------------------------------------------------------
!                                                                  DotProduct
!----------------------------------------------------------------------------

MODULE PROCEDURE DotProduct

DotProduct = DOT(x(1:n), y(1:n))
RETURN
END PROCEDURE DotProduct

END SUBMODULE Methods

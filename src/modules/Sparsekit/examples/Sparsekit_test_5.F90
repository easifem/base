!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Independent states of the iterative solvers
!
! Solves two different systems in turn, one step at a time, each with its
! own `SolverState_`. The results must be exactly equal to the results of
! solving each system alone.
!
! Each result line counts the checks of one group. The program stops at the
! first check that fails.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: BiCG
USE Sparsekit, ONLY: BiCGPivot
USE Sparsekit, ONLY: BiCGStab
USE Sparsekit, ONLY: CG
USE Sparsekit, ONLY: CGNR
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRTransposeMatVec
USE Sparsekit, ONLY: DenseToCSR
USE Sparsekit, ONLY: DQGMRES
USE Sparsekit, ONLY: FGMRES
USE Sparsekit, ONLY: FOM
USE Sparsekit, ONLY: GMRES
USE Sparsekit, ONLY: SolverState_
USE Sparsekit, ONLY: TFQMR
USE Test_Method, ONLY: OK
IMPLICIT NONE
CHARACTER(20) :: label
INTEGER(I4B), PARAMETER :: n = 8, cap = 64, nw = 4096, maxstep = 2000
CHARACTER(*), PARAMETER :: names(10) = [CHARACTER(7) :: 'CG', 'CGNR', &
  'BiCG', 'BiCGStab', &
  'TFQMR', 'FOM', 'GMRES', 'DQGMRES', 'FGMRES', 'BiCGPivot']
REAL(DFP) :: vals(cap, 2), rhs(n, 2), exact(n, 2)
INTEGER(I4B) :: cols(cap, 2), rows(n + 1, 2)
INTEGER(I4B) :: isolver, imode, k, checks = 0

CALL setup()
DO imode = 0, 3
  DO isolver = 1, 10
    CALL compare(isolver, imode)
    WRITE (label, '(a,a,i0)') TRIM(names(isolver)), ', mode ', imode
    CALL EndGroup(TRIM(label))
  END DO
END DO

CONTAINS

SUBROUTINE require(passed, label)
  LOGICAL(LGT), INTENT(IN) :: passed
  CHARACTER(*), INTENT(IN) :: label
  IF (.NOT. passed) THEN
    CALL OK(.FALSE., label)
    ERROR STOP 1
  END IF
  checks = checks + 1
END SUBROUTINE require

! Writes one result for all checks since the last call
SUBROUTINE EndGroup(label)
  CHARACTER(*), INTENT(IN) :: label
  CHARACTER(20) :: total
  WRITE (total, '(i0)') checks
  CALL OK(checks .GT. 0, label//': '//TRIM(total)//' checks')
  checks = 0
END SUBROUTINE EndGroup

! Two SPD tridiagonal systems with different diagonals and solutions.
SUBROUTINE setup()
  REAL(DFP) :: dense(n, n)
  INTEGER(I4B) :: i, ierr
  DO k = 1, 2
    dense = 0
    DO i = 1, n
      dense(i, i) = 2 + 2*k
      IF (i .LT. n) THEN
        dense(i, i + 1) = -1
        dense(i + 1, i) = -1
      END IF
    END DO
    CALL DenseToCSR(n, n, cap, dense, n, vals(:, k), cols(:, k), rows(:, k), &
      ierr)
    CALL require(ierr .EQ. 0, 'setup')
    exact(:, k) = [(REAL(i*k, DFP)/3, i=1, n)]
    rhs(:, k) = MATMUL(dense, exact(:, k))
  END DO
END SUBROUTINE setup

SUBROUTINE start(mode, ipar, fpar, sol, w)
  INTEGER(I4B), INTENT(IN) :: mode
  INTEGER(I4B), INTENT(OUT) :: ipar(16)
  REAL(DFP), INTENT(OUT) :: fpar(16), sol(n), w(nw)
  ipar = 0
  fpar = 0
  sol = 0
  w = 0
  ipar(2) = mode
  ipar(3) = 1
  ipar(4) = nw
  ipar(5) = n
  ipar(6) = 200
  fpar(1) = 1.0e-12_DFP
  fpar(2) = 1.0e-14_DFP
END SUBROUTINE start

! One reverse-communication step of solver `which` on system `sys`,
  !! answering the request it leaves in ipar(1). Returns .true. when done.
LOGICAL(LGT) FUNCTION advance(which, sys, ipar, fpar, sol, w, &
  state) RESULT(done)
  INTEGER(I4B), INTENT(IN) :: which, sys
  INTEGER(I4B), INTENT(INOUT) :: ipar(16)
  REAL(DFP), INTENT(INOUT) :: fpar(16), sol(n), w(nw)
  TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
  SELECT CASE (which)
  CASE (1)
    CALL CG(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (2)
    CALL CGNR(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (3)
    CALL BiCG(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (4)
    CALL BiCGStab(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (5)
    CALL TFQMR(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (6)
    CALL FOM(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (7)
    CALL GMRES(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (8)
    CALL DQGMRES(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (9)
    CALL FGMRES(n, rhs(:, sys), sol, ipar, fpar, w, state)
  CASE (10)
    CALL BiCGPivot(n, rhs(:, sys), sol, ipar, fpar, w, state)
  END SELECT
  done = ipar(1) .LE. 0
  IF (done) RETURN
  SELECT CASE (ipar(1))
  CASE (1)
    CALL CSRMatVec(n, w(ipar(8):), w(ipar(9):), vals(:, sys), cols(:, sys), &
      rows(:, sys))
  CASE (2)
    CALL CSRTransposeMatVec(n, w(ipar(8):), w(ipar(9):), vals(:, sys), &
      cols(:, sys), &
      rows(:, sys))
  CASE (3:6)
    ! identity preconditioner
    w(ipar(9):ipar(9) + n - 1) = w(ipar(8):ipar(8) + n - 1)
  CASE default
    CALL require(.FALSE., 'unexpected request from '//TRIM(names(which)))
  END SELECT
END FUNCTION advance

SUBROUTINE compare(which, mode)
  INTEGER(I4B), INTENT(IN) :: which, mode
  INTEGER(I4B) :: ipar(16, 2), ip(16), steps(2), alone(2), sys, step
  REAL(DFP) :: fpar(16, 2), fp(16), sol(n, 2), w(nw, 2), ref(n, 2)
  TYPE(SolverState_) :: state(2)
  LOGICAL(LGT) :: done(2)
  CHARACTER(:), ALLOCATABLE :: tag

  tag = TRIM(names(which))//' mode '//ACHAR(IACHAR('0') + mode)
  ! Each system alone, with the solver's shared (SPARSKIT) state.
  DO sys = 1, 2
    CALL start(mode, ip, fp, ref(:, sys), w(:, 1))
    DO step = 1, maxstep
      IF (advance(which, sys, ip, fp, ref(:, sys), w(:, 1))) EXIT
    END DO
    CALL require(ip(1) .EQ. 0, tag//': converged alone')
    CALL require(MAXVAL(ABS(ref(:, sys) - exact(:, &
      sys))) .LT. 1.0e-8_DFP, tag//': solution')
    alone(sys) = step
  END DO
  ! Both systems interleaved step by step, each with its own state.
  DO sys = 1, 2
    CALL start(mode, ipar(:, sys), fpar(:, sys), sol(:, sys), w(:, sys))
  END DO
  steps = 0
  done = .FALSE.
  DO step = 1, maxstep
    DO sys = 1, 2
      IF (done(sys)) CYCLE
      steps(sys) = steps(sys) + 1
      done(sys) = advance(which, sys, ipar(:, sys), fpar(:, sys), sol(:, &
        sys), w(:, sys), state(sys))
    END DO
    IF (ALL(done)) EXIT
  END DO
  CALL require(ALL(ipar(1, :) .EQ. 0), tag//': converged interleaved')
  CALL require(ALL(steps .EQ. alone), tag//': same number of steps')
  CALL require(ALL(sol .EQ. ref), tag//': identical solutions')
END SUBROUTINE compare

END PROGRAM main

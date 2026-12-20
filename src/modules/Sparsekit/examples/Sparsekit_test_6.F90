!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Iterative solvers in special cases
!
! Covers an exact initial guess, an exact solution after a few steps and
! breakdowns. It also covers tests on the change of the solution and
! external tests that never pass.
!
! Each result line counts the checks of one group. The program stops at the
! first check that fails.

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: BiCG
USE Sparsekit, ONLY: BiCGPivot
USE Sparsekit, ONLY: BiCGStab
USE Sparsekit, ONLY: CG
USE Sparsekit, ONLY: CGNR
USE Sparsekit, ONLY: DQGMRES
USE Sparsekit, ONLY: FGMRES
USE Sparsekit, ONLY: FOM
USE Sparsekit, ONLY: GMRES
USE Sparsekit, ONLY: TFQMR
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: ld = 20, nw = 4000
INTEGER(I4B), PARAMETER :: tests(5) = [1, 2, -1, -2, 999]
CHARACTER(*), PARAMETER :: names(10) = [CHARACTER(7) :: 'CG', 'CGNR', &
  'BiCG', 'BiCGStab', 'TFQMR', 'FOM', 'GMRES', 'DQGMRES', 'FGMRES', &
    'BiCGPivot']
REAL(DFP) :: a(ld, ld), b(ld), x(ld), fpar(16), w(nw)
INTEGER(I4B) :: ipar(16), n, checks = 0
! The external test passes when the residual is at most `accept`.
REAL(DFP) :: accept = -1

CALL test_exact_guess()
CALL EndGroup('exact guess')
CALL test_exact_solution()
CALL EndGroup('exact solution')
CALL test_last_step()
CALL EndGroup('last step')
CALL test_change_of_solution()
CALL EndGroup('change of solution')
CALL test_external_test()
CALL EndGroup('external test')
CALL test_breakdown()
CALL EndGroup('breakdown')
CALL test_small_matrices()
CALL EndGroup('small matrices')

CONTAINS

SUBROUTINE require(passed, which, label)
  LOGICAL(LGT), INTENT(IN) :: passed
  INTEGER(I4B), INTENT(IN) :: which
  CHARACTER(*), INTENT(IN) :: label
  IF (.NOT. passed) THEN
    CALL OK(.FALSE., TRIM(names(which))//': '//label)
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

REAL(DFP) FUNCTION residual()
  residual = MAXVAL(ABS(b(1:n) - MATMUL(a(1:n, 1:n), x(1:n))))
END FUNCTION residual

SUBROUTINE tridiagonal(m, diagonal, other)
  INTEGER(I4B), INTENT(IN) :: m
  REAL(DFP), INTENT(IN) :: diagonal, other
  INTEGER(I4B) :: i
  n = m
  a = 0
  DO i = 1, n
    a(i, i) = diagonal
    IF (i .LT. n) THEN
      a(i, i + 1) = other
      a(i + 1, i) = other
    END IF
  END DO
END SUBROUTINE tridiagonal

! Solve with the initial guess in `x`. Preconditioners are the identity.
SUBROUTINE solve(which, test, mode, limit)
  INTEGER(I4B), INTENT(IN) :: which, test, mode, limit
  INTEGER(I4B) :: calls
  REAL(DFP) :: sx(ld)
  ipar = 0
  fpar = 0
  w = 0
  ipar(2) = mode
  ipar(3) = test
  ipar(4) = nw
  ipar(5) = 10
  ipar(6) = limit
  fpar(1) = 1.0e-8_DFP
  fpar(2) = 1.0e-12_DFP
  DO calls = 1, 2000
    SELECT CASE (which)
    CASE (1)
      CALL CG(n, b, x, ipar, fpar, w)
    CASE (2)
      CALL CGNR(n, b, x, ipar, fpar, w)
    CASE (3)
      CALL BiCG(n, b, x, ipar, fpar, w)
    CASE (4)
      CALL BiCGStab(n, b, x, ipar, fpar, w)
    CASE (5)
      CALL TFQMR(n, b, x, ipar, fpar, w)
    CASE (6)
      CALL FOM(n, b, x, ipar, fpar, w)
    CASE (7)
      CALL GMRES(n, b, x, ipar, fpar, w)
    CASE (8)
      CALL DQGMRES(n, b, x, ipar, fpar, w)
    CASE (9)
      CALL FGMRES(n, b, x, ipar, fpar, w)
    CASE (10)
      CALL BiCGPivot(n, b, x, ipar, fpar, w)
    END SELECT
    IF (ipar(1) .LE. 0) RETURN
    SELECT CASE (ipar(1))
    CASE (1)
      w(ipar(9):ipar(9) + n - 1) = MATMUL(a(1:n, 1:n), &
        w(ipar(8):ipar(8) + n - 1))
    CASE (2)
      w(ipar(9):ipar(9) + n - 1) = MATMUL(TRANSPOSE(a(1:n, 1:n)), &
        w(ipar(8):ipar(8) + n - 1))
    CASE (3:6)
      w(ipar(9):ipar(9) + n - 1) = w(ipar(8):ipar(8) + n - 1)
    CASE (10)
      sx = x
      IF (ipar(8) .GT. 0) sx(1:n) = x(1:n) + w(ipar(8):ipar(8) + n - 1)
      ipar(11) = MERGE(1, 0, MAXVAL(ABS(b(1:n) - MATMUL(a(1:n, 1:n), &
        sx(1:n)))) .LE. accept)
    END SELECT
  END DO
  CALL require(.FALSE., which, 'the solve does not end')
END SUBROUTINE solve

SUBROUTINE test_exact_guess()
  INTEGER(I4B) :: which, it, mode
  CALL tridiagonal(5, 4.0_DFP, 1.0_DFP)
  b = 0
  b(1:n) = SUM(a(1:n, 1:n), 2)
  DO which = 1, 10
    DO it = 1, 5
      DO mode = 0, 3
        x = 1
        CALL solve(which, tests(it), mode, 100)
        CALL require(ipar(1) .EQ. 0 .AND. ipar(7) .EQ. 1, which, &
          'exact guess status')
        CALL require(ALL(x .EQ. 1), which, 'exact guess is kept')
      END DO
    END DO
  END DO
END SUBROUTINE test_exact_guess

SUBROUTINE test_exact_solution()
  INTEGER(I4B) :: which, it, mode, i
  ! One step is exact.
  DO which = 1, 10
    DO it = 1, 4
      DO mode = 0, 3
        CALL tridiagonal(5, 2.0_DFP, 0.0_DFP)
        b = 2
        x = 0
        CALL solve(which, tests(it), mode, 100)
        CALL require(ipar(1) .EQ. 0, which, 'multiple of I: status')
        CALL require(residual() .LT. 1.0e-12_DFP, which, 'multiple of I')
      END DO
    END DO
  END DO
  ! The Krylov solvers need all 6 steps for a cyclic shift.
  DO which = 6, 9
    DO it = 1, 5
      DO mode = 0, 3
        CALL tridiagonal(6, 0.0_DFP, 0.0_DFP)
        DO i = 1, n
          a(i, 1 + MOD(i, n)) = 1
        END DO
        b = 0
        b(1) = 1
        x = 0
        CALL solve(which, tests(it), mode, 100)
        ! DQGMRES takes a step of length zero as a small change.
        IF (which .EQ. 8 .AND. tests(it) .LT. 0) CYCLE
        CALL require(ipar(1) .EQ. 0, which, 'cyclic shift: status')
        CALL require(residual() .LT. 1.0e-12_DFP, which, 'cyclic shift')
      END DO
    END DO
  END DO
END SUBROUTINE test_exact_solution

! TFQMR finds the solution in the second half of a step. The other matrix
! gives a pivot of rounding errors in DQGMRES.
SUBROUTINE test_last_step()
  INTEGER(I4B) :: it
  DO it = 1, 5
    n = 3
    a = 0
    b = 0
    b(1:3) = [1, 2, -1]
    a(1, 1:3) = [-1, -1, 0]
    a(2, 1:3) = [0, -1, 0]
    a(3, 1:3) = [0, -1, -1]
    x = 0
    CALL solve(5, tests(it), 0, 40)
    CALL require(ipar(1) .EQ. 0, 5, 'second half of a step: status')
    CALL require(residual() .LT. 1.0e-12_DFP, 5, 'second half of a step')
    a(1, 1:3) = [-1, 1, -1]
    a(2, 1:3) = [-1, -1, 0]
    a(3, 1:3) = [-1, -1, -1]
    x = 0
    ! With tests -1 and -2, rounding errors can spoil the solution.
    IF (tests(it) .LT. 0) CYCLE
    CALL solve(8, tests(it), 0, 40)
    CALL require(ipar(1) .NE. 0 .OR. residual() .LT. 1.0e-6_DFP, 8, &
      'false convergence')
  END DO
END SUBROUTINE test_last_step

SUBROUTINE test_change_of_solution()
  INTEGER(I4B) :: which, it, mode, i
  REAL(DFP) :: r(ld), v(ld), alpha, first(10), limit
  ! An indefinite matrix gives steps of both signs.
  CALL tridiagonal(6, 0.0_DFP, 0.3_DFP)
  DO i = 1, n
    a(i, i) = MERGE(-1, 1, i .LE. 4)*(1 + i)
  END DO
  b = 0
  b(1:6) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP, 2.0_DFP, &
    1.0_DFP]
  DO which = 1, 10
    DO it = 3, 4
      DO mode = 0, 3
        x = 0
        CALL solve(which, tests(it), mode, 200)
        CALL require(ipar(1) .EQ. 0, which, 'indefinite: status')
        CALL require(residual() .LT. 1.0e-6_DFP, which, 'indefinite')
      END DO
    END DO
  END DO
  ! The limit uses the first change of the solution.
  CALL tridiagonal(20, 100.0_DFP, -45.0_DFP)
  b = 1
  b(1) = 7
  r = b
  v = MATMUL(a, r)
  alpha = DOT_PRODUCT(r, r)/DOT_PRODUCT(r, v)
  first = alpha*NORM2(r)
  first(5) = first(5)/(1 + SUM((r - alpha*v)**2)/SUM(r**2))
  first(2) = NORM2(v)**3/SUM(MATMUL(a, v)**2)
  DO which = 1, 10
    IF (which .EQ. 4 .OR. (which .GE. 6 .AND. which .LE. 9)) CYCLE
    x = 0
    CALL solve(which, -1, 0, 400)
    CALL require(ipar(1) .EQ. 0, which, 'first change: status')
    CALL require(residual() .LT. 1.0e-5_DFP, which, 'first change')
    CALL require(ABS(fpar(3) - first(which)) .LT. 1.0e-12_DFP, which, &
      'fpar(3) is the first change')
    CALL require(ABS(fpar(4) - 1.0e-8_DFP*fpar(3) - 1.0e-12_DFP) &
      .LT. 1.0e-20_DFP, which, 'fpar(4) uses the first change')
  END DO
  ! A negative first step gives the same limit.
  x = 0
  CALL solve(5, -1, 0, 400)
  limit = fpar(4)
  a = -a
  x = 0
  CALL solve(5, -1, 0, 400)
  CALL require(ipar(1) .EQ. 0, 5, 'negative step: status')
  CALL require(ABS(fpar(4) - limit) .LT. 1.0e-20_DFP, 5, &
    'negative step: limit')
END SUBROUTINE test_change_of_solution

SUBROUTINE test_external_test()
  INTEGER(I4B) :: which, mode
  CALL tridiagonal(20, 100.0_DFP, -45.0_DFP)
  b = 1
  b(1) = 7
  DO which = 1, 10
    DO mode = 0, 3
      accept = -1
      x = 0
      CALL solve(which, 999, mode, 12)
      CALL require(ipar(1) .EQ. -1, which, 'external test: limit status')
      CALL require(ipar(7) .LE. 13, which, 'external test: limit')
      CALL require(residual() .LT. 6.0_DFP, which, 'external test: sol')
      accept = 1.0e-9_DFP
      x = 0
      CALL solve(which, 999, 0, 200)
      CALL require(ipar(1) .EQ. 0, which, 'external test: status')
      CALL require(residual() .LT. 1.0e-8_DFP, which, 'external test')
      accept = -1
    END DO
  END DO
END SUBROUTINE test_external_test

SUBROUTINE test_breakdown()
  INTEGER(I4B) :: which, mode, k
  ! BiCG and BiCGPivot break down after one good step.
  DO k = 1, 2
    which = MERGE(3, 10, k .EQ. 1)
    DO mode = 0, 3
      CALL tridiagonal(2, 2.0_DFP, 0.0_DFP)
      a(2, 1) = 1
      a(2, 2) = 1
      b = 0
      b(1) = 1
      x = 0
      CALL solve(which, 1, mode, 100)
      CALL require(ipar(1) .EQ. -3, which, 'breakdown status')
      CALL require(MAXVAL(ABS(x(1:2) - [0.5_DFP, 0.0_DFP])) &
        .LT. 1.0e-14_DFP, which, 'breakdown keeps the last step')
    END DO
  END DO
END SUBROUTINE test_breakdown

! All 2 x 2 matrices with elements -1, 0 and 1.
SUBROUTINE test_small_matrices()
  INTEGER(I4B) :: which, it, v, k, i, j
  LOGICAL(LGT) :: regular
  n = 2
  DO v = 0, 80
    k = v
    a = 0
    DO i = 1, 2
      DO j = 1, 2
        a(i, j) = MOD(k, 3) - 1
        k = k/3
      END DO
    END DO
    b = 0
    b(1:2) = [1, 2]
    regular = ABS(a(1, 1)*a(2, 2) - a(1, 2)*a(2, 1)) .GT. 0.5_DFP
    DO which = 1, 10
      DO it = 1, 5
        x = 0
        CALL solve(which, tests(it), 0, 60)
        IF (.NOT. regular) CYCLE
        CALL require(ALL(IEEE_IS_FINITE(x(1:2))), which, '2 x 2: finite')
        IF (tests(it) .LT. 1 .OR. tests(it) .GT. 2) CYCLE
        CALL require((ipar(1) .EQ. 0) .EQV. (residual() &
          .LT. 1.0e-9_DFP), which, '2 x 2: status')
        ! The Krylov solvers cannot break down.
        IF (which .EQ. 2 .OR. (which .GE. 6 .AND. which .LE. 9)) &
          CALL require(ipar(1) .EQ. 0, which, '2 x 2: solved')
      END DO
    END DO
  END DO
END SUBROUTINE test_small_matrices

END PROGRAM main

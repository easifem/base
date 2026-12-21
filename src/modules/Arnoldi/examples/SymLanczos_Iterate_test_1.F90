!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The symmetric solver against exact eigenvalues
!
! Description:
!   The solver must find the eigenvalues that `which` selects. The residuals
!   must be small, the eigenvectors must be orthonormal, and the counters
!   must equal the number of products.
!
!   The problem is K = tridiag(-1, 2, -1) and M = tridiag(1, 4, 1) / 6.
!   Both have the same eigenvectors, so all eigenvalues are known.

PROGRAM main
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: SymLanczos_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE SymLanczos_Method, ONLY: Iterate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E+6_DFP * EPSILON(1.0_DFP)
!! allowed error of the results
CHARACTER(2), PARAMETER :: orders(5) = ["LM", "SM", "LA", "SA", "BE"]
INTEGER(I4B), PARAMETER :: n = 60
INTEGER(I4B) :: ii, mode
REAL(DFP) :: K(n, n), M(n, n), op(n, n), x0(n), eigK(n), eigM(n), theta(n)
CHARACTER(20) :: label

CALL MakeMatrices()
theta = [(COS(ii * Pi / (n + 1)), ii=1, n)]
eigK = 2.0_DFP - 2.0_DFP * theta
eigM = (4.0_DFP + 2.0_DFP * theta) / 6.0_DFP
x0 = [(1.0_DFP + 0.1_DFP * ii + SIN(REAL(ii * ii, DFP)), ii=1, n)]

! Test 1: standard problem, all values of which
DO ii = 1, 5
  CALL Check("mode 1, "//orders(ii), 1_I4B, orders(ii), 4_I4B, 15_I4B)
END DO

! Test 2: small and large bases, one eigenvalue. The case with maxIter may
! not converge.
CALL Check("nev 1, ncv 2", 1_I4B, "LA", 1_I4B, 2_I4B, maxIter=300_I4B)
CALL Check("nev 1, ncv 5", 1_I4B, "LA", 1_I4B, 5_I4B)
CALL Check("nev 1, ncv 8", 1_I4B, "SA", 1_I4B, 8_I4B)
CALL Check("nev 9, ncv 10", 1_I4B, "LM", 9_I4B, 10_I4B)
CALL Check("ncv = n", 1_I4B, "SA", 5_I4B, n)
CALL Check("BE, odd nev", 1_I4B, "BE", 5_I4B, 14_I4B)

! Test 3: random starting vector
CALL Check("random start", 1_I4B, "LM", 4_I4B, 15_I4B, isRandom=.TRUE.)

! Test 4: maxIter reached
CALL Check("maxIter 2", 1_I4B, "SM", 4_I4B, 9_I4B, maxIter=2_I4B)

! Test 5: shifts given by the caller
CALL Check("user shifts", 1_I4B, "LA", 4_I4B, 15_I4B, isUserShift=.TRUE.)

! Test 6: generalized problems, modes 2 to 5
DO mode = 2, 5
  DO ii = 1, 5
    IF (mode .EQ. 5 .AND. ii .EQ. 2) CYCLE
    WRITE (label, "(A,I0,2A)") "mode ", mode, ", ", orders(ii)
    CALL Check(label, mode, orders(ii), 4_I4B, 15_I4B)
  END DO
END DO

! Test 7: the starting vector lies in an invariant subspace of size 6, so
! that the solver must continue with new random vectors. Each eigenvalue
! has multiplicity 10, so any of its copies may come.
K = 0.0_DFP
DO ii = 1, n
  K(ii, ii) = REAL(MOD(ii, 6_I4B) + 1, DFP)
  eigK(ii) = K(ii, ii)
END DO
CALL Check("restart", 1_I4B, "LA", 4_I4B, 15_I4B, isMultiple=.TRUE.)

CONTAINS

SUBROUTINE MakeMatrices()
  INTEGER(I4B) :: ii
  K = 0.0_DFP
  M = 0.0_DFP
  DO ii = 1, n
    K(ii, ii) = 2.0_DFP
    M(ii, ii) = 4.0_DFP / 6.0_DFP
    IF (ii .EQ. n) CYCLE
    K(ii, ii + 1) = -1.0_DFP
    K(ii + 1, ii) = -1.0_DFP
    M(ii, ii + 1) = 1.0_DFP / 6.0_DFP
    M(ii + 1, ii) = 1.0_DFP / 6.0_DFP
  END DO
END SUBROUTINE MakeMatrices

! inv(A) B with Gauss elimination and row pivoting
FUNCTION SolveDense(A, B) RESULT(ans)
  REAL(DFP), INTENT(IN) :: A(:, :), B(:, :)
  REAL(DFP) :: ans(SIZE(B, 1), SIZE(B, 2))
  REAL(DFP) :: W(SIZE(A, 1), SIZE(A, 1) + SIZE(B, 2)), row(SIZE(W, 2))
  INTEGER(I4B) :: ii, jj, p, m
  m = SIZE(A, 1)
  W(:, 1:m) = A
  W(:, m + 1:) = B
  DO ii = 1, m
    p = ii - 1 + MAXLOC(ABS(W(ii:, ii)), 1)
    row = W(p, :)
    W(p, :) = W(ii, :)
    W(ii, :) = row / row(ii)
    DO jj = 1, m
      IF (jj .NE. ii) W(jj, :) = W(jj, :) - W(jj, ii) * W(ii, :)
    END DO
  END DO
  ans = W(:, m + 1:)
END FUNCTION SolveDense

SUBROUTINE Check(label, mode, which, nev, ncv, isRandom, maxIter, &
                 isUserShift, isMultiple)
  CHARACTER(*), INTENT(IN) :: label, which
  INTEGER(I4B), INTENT(IN) :: mode, nev, ncv
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isRandom, isUserShift, isMultiple
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter

  TYPE(SymLanczos_) :: obj
  REAL(DFP) :: B(n, n), A(n, n), sigma, d(nev), z(n, nev), bounds(nev)
  REAL(DFP) :: dOnly(nev), lambda(n), wanted(nev), gram(nev, nev), err, scale
  INTEGER(I4B) :: info, task, jj, maxIter0, nconv, numB, numOp
  LOGICAL(LGT) :: isShift

  maxIter0 = 30000
  IF (PRESENT(maxIter)) maxIter0 = maxIter
  isShift = PRESENT(isUserShift)

  ! theta has the eigenvalues of op, lambda those of the problem
  sigma = 0.5_DFP
  B = M
  A = M
  lambda = eigK / eigM
  SELECT CASE (mode)
  CASE (1)
    A = Identity()
    B = A
    op = K
    lambda = eigK
    theta = eigK
  CASE (2)
    op = SolveDense(M, K)
    theta = eigK / eigM
  CASE (3)
    op = SolveDense(K - sigma * M, M)
    theta = eigM / (eigK - sigma * eigM)
  CASE (4)
    B = K
    op = SolveDense(K - sigma * M, K)
    theta = eigK / (eigK - sigma * eigM)
  CASE (5)
    op = SolveDense(K - sigma * M, K + sigma * M)
    theta = (eigK + sigma * eigM) / (eigK - sigma * eigM)
  END SELECT

  IF (PRESENT(isRandom)) THEN
    CALL Initiate(obj, n, nev, which=which, ncv=ncv, mode=mode, &
                  maxIter=maxIter0, isUserShift=isShift)
  ELSE
    CALL Initiate(obj, n, nev, which=which, ncv=ncv, mode=mode, &
                  maxIter=maxIter0, isUserShift=isShift, startVec=x0)
  END IF

  numB = 0
  numOp = 0
  DO
    CALL Iterate(obj, task)
    SELECT CASE (task)
    CASE (opt%done)
      EXIT
    CASE (opt%getShifts)
      obj%shifts(1:obj%numShift) = obj%ritz(1:obj%numShift)
    CASE (opt%applyB)
      numB = numB + 1
      obj%workd(:, obj%iy) = MATMUL(B, obj%workd(:, obj%ix))
    CASE (opt%applyOp, opt%applyOpInit)
      numOp = numOp + 1
      obj%workd(:, obj%iy) = MATMUL(op, obj%workd(:, obj%ix))
      IF (mode .EQ. 2) &
        obj%workd(:, obj%ix) = MATMUL(K, obj%workd(:, obj%ix))
    END SELECT
  END DO

  nconv = obj%numConverged
  ! if the solver stops at the limit, numIter is maxIter + 1
  CALL OK(obj%numOp .EQ. numOp .AND. obj%numB .EQ. numB .AND. &
          obj%numIter .LE. maxIter0 + 1, label//": counters")
  IF (PRESENT(maxIter)) THEN
    CALL OK((obj%info .EQ. 0) .EQV. (nconv .GE. nev), &
            label//": info and numConverged agree")
  ELSE
    CALL OK(obj%info .EQ. 0 .AND. nconv .EQ. nev, label//": converged")
  END IF
  IF (nconv .EQ. 0) RETURN

  ! values without vectors, it must come first
  CALL GetEigenPairs(obj, dOnly, sigma=sigma, info=info)
  CALL OK(info .EQ. 0, label//": GetEigenPairs, values only")
  CALL GetEigenPairs(obj, d, z, sigma=sigma, bounds=bounds, info=info)
  CALL OK(info .EQ. 0, label//": GetEigenPairs")

  scale = MAX(1.0_DFP, MAXVAL(ABS(d(1:nconv))))
  CALL OK(ALL(d(1:nconv - 1) .LE. d(2:nconv)), label//": ascending order")
  err = MAXVAL(ABS(dOnly(1:nconv) - d(1:nconv)))
  CALL OK(err .LE. tol * scale, label//": values only, same eigenvalues")

  IF (PRESENT(isMultiple) .OR. nconv .LT. nev) THEN
    err = 0.0_DFP
    DO jj = 1, nconv
      err = MAX(err, MINVAL(ABS(lambda - d(jj))))
    END DO
  ELSE
    wanted = Select(which, theta, lambda, nev)
    err = MAXVAL(ABS(d - wanted))
  END IF
  CALL OK(err .LE. tol * scale, label//": exact eigenvalues")

  err = 0.0_DFP
  DO jj = 1, nconv
    err = MAX(err, MAXVAL(ABS(MATMUL(K, z(:, jj)) - &
                              d(jj) * MATMUL(A, z(:, jj)))))
  END DO
  CALL OK(err .LE. tol * scale, label//": residual")
  CALL OK(ALL(bounds(1:nconv) .GE. 0.0_DFP) .AND. &
          ALL(bounds(1:nconv) .LE. tol * scale), label//": error estimates")

  gram = MATMUL(TRANSPOSE(z), MATMUL(B, z))
  DO jj = 1, nconv
    gram(jj, jj) = gram(jj, jj) - 1.0_DFP
  END DO
  err = MAXVAL(ABS(gram(1:nconv, 1:nconv)))
  CALL OK(err .LE. tol, label//": orthonormal eigenvectors")

  CALL GetEigenPairs(obj, d, z, info=info)
  CALL OK(info .EQ. -18, label//": second call with vectors is refused")
END SUBROUTINE Check

! The nev values of lambda for which theta is at the end of the spectrum that
! which selects, in ascending order
FUNCTION Select(which, theta, lambda, nev) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: which
  REAL(DFP), INTENT(IN) :: theta(:), lambda(:)
  INTEGER(I4B), INTENT(IN) :: nev
  REAL(DFP) :: ans(nev), key(SIZE(theta))
  LOGICAL(LGT) :: isFree(SIZE(theta))
  INTEGER(I4B) :: ii, jj

  key = theta
  IF (which(2:2) .EQ. "M") key = ABS(theta)
  IF (which(1:1) .EQ. "S") key = -key
  isFree = .TRUE.
  DO ii = 1, nev
    jj = MAXLOC(key, 1, isFree)
    ! both ends, first the high end
    IF (which .EQ. "BE" .AND. MOD(ii, 2_I4B) .EQ. 0) &
      jj = MINLOC(key, 1, isFree)
    isFree(jj) = .FALSE.
  END DO
  DO ii = 1, nev
    jj = MINLOC(lambda, 1,.NOT. isFree)
    ans(ii) = lambda(jj)
    isFree(jj) = .TRUE.
  END DO
END FUNCTION Select

PURE FUNCTION Identity() RESULT(ans)
  REAL(DFP) :: ans(n, n)
  INTEGER(I4B) :: ii
  ans = 0.0_DFP
  DO ii = 1, n
    ans(ii, ii) = 1.0_DFP
  END DO
END FUNCTION Identity

END PROGRAM main

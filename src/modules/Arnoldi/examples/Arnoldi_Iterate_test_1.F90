!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The nonsymmetric solver against dense eigenvalues
!
! Description:
!   The solver must find the eigenvalues that `which` selects. The reference
!   is GEEV of LAPACK, which finds all eigenvalues of the dense operator.
!   The residuals must be small, and the counters must equal the number of
!   products.
!
!   K is tridiagonal and not symmetric. It has real eigenvalues and conjugate
!   pairs. M = tridiag(1, 4, 1) / 6.

PROGRAM main
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: Arnoldi_
USE Arnoldi_Method, ONLY: GetEigenPairs
USE Arnoldi_Method, ONLY: Initiate
USE Arnoldi_Method, ONLY: Iterate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTERFACE F77_GEEV
  SUBROUTINE CGEEV(jobvl, jobvr, n, a, lda, w, vl, ldvl, vr, ldvr, work, &
                   lwork, rwork, info)
    IMPORT :: I4B, REAL32
    CHARACTER(1), INTENT(IN) :: jobvl, jobvr
    INTEGER(I4B), INTENT(IN) :: n, lda, ldvl, ldvr, lwork
    COMPLEX(REAL32), INTENT(INOUT) :: a(lda, *), w(*), vl(ldvl, *), &
                                      vr(ldvr, *), work(*)
    REAL(REAL32), INTENT(INOUT) :: rwork(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE CGEEV
  SUBROUTINE ZGEEV(jobvl, jobvr, n, a, lda, w, vl, ldvl, vr, ldvr, work, &
                   lwork, rwork, info)
    IMPORT :: I4B, REAL64
    CHARACTER(1), INTENT(IN) :: jobvl, jobvr
    INTEGER(I4B), INTENT(IN) :: n, lda, ldvl, ldvr, lwork
    COMPLEX(REAL64), INTENT(INOUT) :: a(lda, *), w(*), vl(ldvl, *), &
                                      vr(ldvr, *), work(*)
    REAL(REAL64), INTENT(INOUT) :: rwork(*)
    INTEGER(I4B), INTENT(OUT) :: info
  END SUBROUTINE ZGEEV
END INTERFACE F77_GEEV

REAL(DFP), PARAMETER :: tol = 1.0E+6_DFP * EPSILON(1.0_DFP)
!! allowed error of the results
CHARACTER(2), PARAMETER :: orders(6) = ["LM", "SM", "LR", "SR", "LI", "SI"]
COMPLEX(DFPC), PARAMETER :: shift = (0.5_DFP, 0.7_DFP)
INTEGER(I4B), PARAMETER :: n = 60
INTEGER(I4B) :: ii, mode
REAL(DFP) :: K(n, n), op(n, n), x0(n)
REAL(DFP) :: M(n, n)
CHARACTER(20) :: label

CALL MakeMatrices()
x0 = [(1.0_DFP + 0.1_DFP * ii + SIN(REAL(ii * ii, DFP)), ii=1, n)]

! Test 1: standard problem, all values of which
DO ii = 1, 6
  CALL Check("mode 1, "//orders(ii), 1_I4B, orders(ii), 4_I4B, 35_I4B)
END DO

! Test 2: small and large bases, one eigenvalue. The two cases with maxIter
! may not converge.
CALL Check("nev 1, ncv 3", 1_I4B, "LM", 1_I4B, 3_I4B, maxIter=300_I4B)
CALL Check("nev 1, ncv 5", 1_I4B, "LM", 1_I4B, 5_I4B)
CALL Check("nev 1, ncv 8", 1_I4B, "LR", 1_I4B, 8_I4B)
CALL Check("nev 9, ncv 11", 1_I4B, "LM", 9_I4B, 11_I4B, maxIter=300_I4B)
CALL Check("ncv = n", 1_I4B, "SR", 5_I4B, n)
CALL Check("nev 5", 1_I4B, "LM", 5_I4B, 20_I4B)

! Test 3: random starting vector
CALL Check("random start", 1_I4B, "LM", 4_I4B, 20_I4B, isRandom=.TRUE.)

! Test 4: maxIter reached
CALL Check("maxIter 2", 1_I4B, "SM", 4_I4B, 9_I4B, maxIter=2_I4B)

! Test 5: shifts given by the caller
CALL Check("user shifts", 1_I4B, "LM", 4_I4B, 20_I4B, isUserShift=.TRUE.)

! Test 6: generalized problems
DO mode = 2, 4
  DO ii = 1, 6
    WRITE (label, "(A,I0,2A)") "mode ", mode, ", ", orders(ii)
    IF (mode .EQ. 2 .AND. orders(ii) .EQ. "LI") THEN
      ! may not converge
      CALL Check(label, mode, orders(ii), 4_I4B, 40_I4B, maxIter=300_I4B)
      CYCLE
    END IF
    CALL Check(label, mode, orders(ii), 4_I4B, 40_I4B)
  END DO
END DO
CALL Check("mode 3, complex shift", 3_I4B, "LM", 4_I4B, 20_I4B, &
             isComplexShift=.TRUE.)

! Test 7: the starting vector lies in an invariant subspace of size 6, so
! that the solver must continue with new random vectors. Each eigenvalue
! has multiplicity 10, so any of its copies may come.
K = 0.0_DFP
DO ii = 1, n
  K(ii, ii) = REAL(MOD(ii, 6_I4B) + 1, DFP)
END DO
CALL Check("restart", 1_I4B, "LR", 4_I4B, 20_I4B, isMultiple=.TRUE.)

CONTAINS

SUBROUTINE MakeMatrices()
  INTEGER(I4B) :: ii
  K = 0.0_DFP
  M = 0.0_DFP
  DO ii = 1, n
    K(ii, ii) = 2.0_DFP + 0.1_DFP * ii
    M(ii, ii) = 4.0_DFP / 6.0_DFP
    IF (ii .EQ. n) CYCLE
    K(ii, ii + 1) = 0.5_DFP
    K(ii + 1, ii) = 0.5_DFP
    ! this gives a conjugate pair
    IF (ii .GT. 10 .AND. MOD(ii, 2_I4B) .EQ. 1) THEN
      K(ii, ii + 1) = 1.0_DFP + 0.02_DFP * ii
      K(ii + 1, ii) = -K(ii, ii + 1)
    END IF
    M(ii, ii + 1) = 1.0_DFP / 6.0_DFP
    M(ii + 1, ii) = 1.0_DFP / 6.0_DFP
  END DO
END SUBROUTINE MakeMatrices

! inv(A) B with Gauss elimination and row pivoting
FUNCTION SolveDense(A, B) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: A(:, :), B(:, :)
  COMPLEX(DFPC) :: ans(SIZE(B, 1), SIZE(B, 2))
  COMPLEX(DFPC) :: W(SIZE(A, 1), SIZE(A, 1) + SIZE(B, 2)), row(SIZE(W, 2))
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
                 isUserShift, isMultiple, isComplexShift)
  CHARACTER(*), INTENT(IN) :: label, which
  INTEGER(I4B), INTENT(IN) :: mode, nev, ncv
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isRandom, isUserShift, isMultiple
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isComplexShift
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter

  TYPE(Arnoldi_) :: obj
  COMPLEX(DFPC) :: cM(n, n), cK(n, n), sigma, x(n), y(n), value(nev + 1)
  COMPLEX(DFPC) :: valueOnly(nev + 1), theta(n), lambda(n)
  REAL(DFP) :: dr(nev + 1), di(nev + 1), z(n, nev + 1)
  REAL(DFP) :: bounds(nev + 1), err, scale
  INTEGER(I4B) :: info, task, jj, maxIter0, nconv, numB, numOp
  LOGICAL(LGT) :: isShift, isOfOp

  maxIter0 = 3000
  IF (PRESENT(maxIter)) maxIter0 = maxIter
  isShift = PRESENT(isUserShift)

  sigma = 0.0_DFP
  ! with a complex shift, the solver returns the eigenvalues of op
  isOfOp = .FALSE.
  cM = M
  cK = K
  SELECT CASE (mode)
  CASE (1)
    op = K
    cM = 0.0_DFP
    DO jj = 1, n
      cM(jj, jj) = 1.0_DFP
    END DO
  CASE (2)
    op = REAL(SolveDense(cM, cK), DFP)
  CASE (3)
    sigma = REAL(shift, DFP)
    isOfOp = PRESENT(isComplexShift)
    IF (isOfOp) sigma = shift
    op = REAL(SolveDense(cK - sigma * cM, cM), DFP)
  CASE (4)
    sigma = shift
    isOfOp = .TRUE.
    op = AIMAG(SolveDense(cK - sigma * cM, cM))
  END SELECT

  ! theta has the eigenvalues of op, lambda those of the problem
  theta = DenseEigenVal(op)
  lambda = theta
  IF (mode .EQ. 3 .AND. .NOT. isOfOp) lambda = sigma + 1.0_DFP / theta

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
      obj%shiftr(1:obj%numShift) = obj%ritzr(1:obj%numShift)
      obj%shifti(1:obj%numShift) = obj%ritzi(1:obj%numShift)
    CASE (opt%applyB)
      numB = numB + 1
      obj%workd(:, obj%iy) = MATMUL(M, obj%workd(:, obj%ix))
    CASE (opt%applyOp, opt%applyOpInit)
      numOp = numOp + 1
      obj%workd(:, obj%iy) = MATMUL(op, obj%workd(:, obj%ix))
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
    CALL OK(obj%info .EQ. 0 .AND. nconv .GE. nev, label//": converged")
  END IF
  IF (nconv .EQ. 0) RETURN

  ! values without vectors, it must come first
  CALL GetEigenPairs(obj, dr, di, sigmar=REAL(sigma, DFP), &
                     sigmai=AIMAG(sigma), info=info)
  CALL OK(info .EQ. 0, label//": GetEigenPairs, values only")
  valueOnly = CMPLX(dr, di, DFPC)
  CALL GetEigenPairs(obj, dr, di, z, sigmar=REAL(sigma, DFP), &
                     sigmai=AIMAG(sigma), bounds=bounds, info=info)
  value = CMPLX(dr, di, DFPC)
  CALL OK(info .EQ. 0, label//": GetEigenPairs")

  scale = MAX(1.0_DFP, MAXVAL(ABS(value(1:nconv))))
  ! the order may differ if only the values are computed
  err = Distance(value(1:nconv), valueOnly(1:nconv))
  CALL OK(err .LE. tol * scale, label//": values only, same eigenvalues")
  err = Distance(value(1:nconv), lambda)
  CALL OK(err .LE. tol * scale, label//": exact eigenvalues")
  IF (nconv .GE. nev .AND. .NOT. PRESENT(isMultiple)) &
    CALL OK(IsSelected(which, theta, lambda, value(1:nconv)), &
            label//": the eigenvalues that which selects")
  CALL OK(ALL(bounds(1:nconv) .GE. 0.0_DFP) .AND. &
          ALL(bounds(1:nconv) .LE. tol * scale), label//": error estimates")

  err = 0.0_DFP
  DO jj = 1, nconv
    x = GetVector(z, di, jj)
    IF (isOfOp) THEN
      y = MATMUL(op, x) - value(jj) * x
    ELSE
      y = MATMUL(cK, x) - value(jj) * MATMUL(cM, x)
    END IF
    err = MAX(err, MAXVAL(ABS(y)) / MAXVAL(ABS(x)))
  END DO
  CALL OK(err .LE. tol * scale, label//": residual")

  CALL GetEigenPairs(obj, dr, di, z, info=info)
  CALL OK(info .EQ. -18, label//": second call with vectors is refused")
END SUBROUTINE Check

! All eigenvalues of a dense matrix
FUNCTION DenseEigenVal(A) RESULT(ans)
  REAL(DFP), INTENT(IN) :: A(:, :)
  COMPLEX(DFPC) :: ans(SIZE(A, 1))
  COMPLEX(DFPC) :: A0(SIZE(A, 1), SIZE(A, 1)), vl(1, 1), vr(1, 1)
  COMPLEX(DFPC) :: work(4 * SIZE(A, 1))
  REAL(DFP) :: rwork(2 * SIZE(A, 1))
  INTEGER(I4B) :: m, info
  m = SIZE(A, 1)
  A0 = A
  CALL F77_GEEV("N", "N", m, A0, m, ans, vl, 1_I4B, vr, 1_I4B, work, &
                4_I4B * m, rwork, info)
  IF (info .NE. 0) ERROR STOP "GEEV failed"
END FUNCTION DenseEigenVal

! Pairs each value of x with a different, close value of ref, and returns the
! largest distance
FUNCTION Distance(x, ref) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: x(:), ref(:)
  REAL(DFP) :: ans
  LOGICAL(LGT) :: isFree(SIZE(ref))
  INTEGER(I4B) :: ii, jj
  ans = 0.0_DFP
  isFree = .TRUE.
  DO ii = 1, SIZE(x)
    jj = MINLOC(ABS(ref - x(ii)), 1, isFree)
    ans = MAX(ans, ABS(ref(jj) - x(ii)))
    isFree(jj) = .FALSE.
  END DO
END FUNCTION Distance

! Checks that no other eigenvalue is a better match for which. The two members
! of a conjugate pair are equally good.
FUNCTION IsSelected(which, theta, lambda, value) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: which
  COMPLEX(DFPC), INTENT(IN) :: theta(:), lambda(:), value(:)
  LOGICAL(LGT) :: ans
  REAL(DFP) :: key(SIZE(theta))
  LOGICAL(LGT) :: isFound(SIZE(theta)), isFree(SIZE(theta))
  INTEGER(I4B) :: ii

  SELECT CASE (which(2:2))
  CASE ("M")
    key = ABS(theta)
  CASE ("R")
    key = REAL(theta, DFP)
  CASE DEFAULT
    key = ABS(AIMAG(theta))
  END SELECT
  IF (which(1:1) .EQ. "S") key = -key

  isFound = .FALSE.
  DO ii = 1, SIZE(value)
    isFree = .NOT. isFound
    isFound(MINLOC(ABS(lambda - value(ii)), 1, isFree)) = .TRUE.
  END DO
  ans = MINVAL(key, isFound) .GE. &
        MAXVAL(key,.NOT. isFound) - tol * MAXVAL(ABS(theta))
END FUNCTION IsSelected

! Eigenvector number jj as a complex vector. The first member of a conjugate
! pair has the vector z(:, jj) + i z(:, jj + 1).
FUNCTION GetVector(z, di, jj) RESULT(ans)
  REAL(DFP), INTENT(IN) :: z(:, :), di(:)
  INTEGER(I4B), INTENT(IN) :: jj
  COMPLEX(DFPC) :: ans(SIZE(z, 1))
  IF (di(jj) .EQ. 0.0_DFP) THEN
    ans = z(:, jj)
  ELSE IF (MOD(COUNT(di(1:jj - 1) .NE. 0.0_DFP), 2) .EQ. 0) THEN
    ans = CMPLX(z(:, jj), z(:, jj + 1), DFPC)
  ELSE
    ans = CMPLX(z(:, jj - 1), -z(:, jj), DFPC)
  END IF
END FUNCTION GetVector

END PROGRAM main

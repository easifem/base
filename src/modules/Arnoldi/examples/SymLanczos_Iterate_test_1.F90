!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The symmetric solver side by side with ARPACK
!
! Description:
!   Both solvers run at the same time on the same problem. At each step, the
!   task and the work columns must be the same. At the end, the counters, the
!   eigenvalues and the eigenvectors are compared.
!
!   In some cases, rounding errors decide the path of the iteration. The two
!   codes then differ if the compilers or their options differ. These cases
!   have `isLoose`, and only their residuals are checked.
!
!   The problem is K = tridiag(-1, 2, -1) and M = tridiag(1, 4, 1) / 6.

PROGRAM main
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: SymLanczos_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE SymLanczos_Method, ONLY: Iterate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTERFACE F77_SAUPD
  SUBROUTINE SSAUPD(ido, bmat, n, which, nev, tol, resid, ncv, v, ldv, &
                    iparam, ipntr, workd, workl, lworkl, info)
    IMPORT :: I4B, REAL32
    CHARACTER(*) :: bmat, which
    INTEGER(I4B) :: ido, n, nev, ncv, ldv, iparam(11), ipntr(11), lworkl, info
    REAL(REAL32) :: tol, resid(*), v(ldv, *), workd(*), workl(*)
  END SUBROUTINE SSAUPD
  SUBROUTINE DSAUPD(ido, bmat, n, which, nev, tol, resid, ncv, v, ldv, &
                    iparam, ipntr, workd, workl, lworkl, info)
    IMPORT :: I4B, REAL64
    CHARACTER(*) :: bmat, which
    INTEGER(I4B) :: ido, n, nev, ncv, ldv, iparam(11), ipntr(11), lworkl, info
    REAL(REAL64) :: tol, resid(*), v(ldv, *), workd(*), workl(*)
  END SUBROUTINE DSAUPD
END INTERFACE F77_SAUPD

INTERFACE F77_SEUPD
  SUBROUTINE SSEUPD(rvec, howmny, select, d, z, ldz, sigma, bmat, n, which, &
                    nev, tol, resid, ncv, v, ldv, iparam, ipntr, workd, &
                    workl, lworkl, info)
    IMPORT :: I4B, LGT, REAL32
    LOGICAL(LGT) :: rvec, select(*)
    CHARACTER(*) :: howmny, bmat, which
    INTEGER(I4B) :: ldz, n, nev, ncv, ldv, iparam(*), ipntr(*), lworkl, info
    REAL(REAL32) :: d(*), z(ldz, *), sigma, tol, resid(*), v(ldv, *), &
                    workd(*), workl(*)
  END SUBROUTINE SSEUPD
  SUBROUTINE DSEUPD(rvec, howmny, select, d, z, ldz, sigma, bmat, n, which, &
                    nev, tol, resid, ncv, v, ldv, iparam, ipntr, workd, &
                    workl, lworkl, info)
    IMPORT :: I4B, LGT, REAL64
    LOGICAL(LGT) :: rvec, select(*)
    CHARACTER(*) :: howmny, bmat, which
    INTEGER(I4B) :: ldz, n, nev, ncv, ldv, iparam(*), ipntr(*), lworkl, info
    REAL(REAL64) :: d(*), z(ldz, *), sigma, tol, resid(*), v(ldv, *), &
                    workd(*), workl(*)
  END SUBROUTINE DSEUPD
END INTERFACE F77_SEUPD

REAL(DFP), PARAMETER :: tolStep = 1.0E+4_DFP * EPSILON(1.0_DFP)
!! allowed difference of the work vectors, relative to their size
REAL(DFP), PARAMETER :: tolEnd = 1.0E+6_DFP * EPSILON(1.0_DFP)
!! allowed difference of the results
REAL(DFP), PARAMETER :: tolRes = 1.0E+6_DFP * EPSILON(1.0_DFP)
!! allowed residual
LOGICAL(LGT), PARAMETER :: isExact = .FALSE.
!! true if both codes have the same compiler options
CHARACTER(2), PARAMETER :: orders(5) = ["LM", "SM", "LA", "SA", "BE"]
INTEGER(I4B), PARAMETER :: n = 60
INTEGER(I4B) :: ii, mode, seed(4)
REAL(DFP) :: K(n, n), M(n, n), op(n, n), x0(n)
CHARACTER(20) :: label

! ARPACK keeps its random seed between solves, so it is passed on here
seed = [1, 3, 5, 7]
CALL MakeMatrices()
x0 = [(1.0_DFP + 0.1_DFP * ii + SIN(REAL(ii * ii, DFP)), ii=1, n)]

! Test 1: standard problem, all values of which
DO ii = 1, 5
  CALL Compare("mode 1, "//orders(ii), 1_I4B, orders(ii), 4_I4B, 15_I4B)
END DO

! Test 2: small and large bases, one eigenvalue
CALL Compare("nev 1, ncv 2", 1_I4B, "LA", 1_I4B, 2_I4B)
CALL Compare("nev 1, ncv 5", 1_I4B, "LA", 1_I4B, 5_I4B)
CALL Compare("nev 1, ncv 8", 1_I4B, "SA", 1_I4B, 8_I4B)
CALL Compare("nev 9, ncv 10", 1_I4B, "LM", 9_I4B, 10_I4B)
CALL Compare("ncv = n", 1_I4B, "SA", 5_I4B, n)
CALL Compare("BE, odd nev", 1_I4B, "BE", 5_I4B, 14_I4B)

! Test 3: random starting vector
CALL Compare("random start", 1_I4B, "LM", 4_I4B, 15_I4B, isRandom=.TRUE.)

! Test 4: maxIter reached
CALL Compare("maxIter 2", 1_I4B, "SM", 4_I4B, 9_I4B, maxIter=2_I4B)

! Test 5: shifts given by the caller
CALL Compare("user shifts", 1_I4B, "LA", 4_I4B, 15_I4B, isUserShift=.TRUE.)

! Test 6: generalized problems, modes 2 to 5
DO mode = 2, 5
  DO ii = 1, 5
    IF (mode .EQ. 5 .AND. ii .EQ. 2) CYCLE
    WRITE (label, "(A,I0,2A)") "mode ", mode, ", ", orders(ii)
    CALL Compare(label, mode, orders(ii), 4_I4B, 15_I4B, &
                 isLoose=mode .GE. 3 .AND. ii .GE. 2 .AND. ii .LE. 4)
  END DO
END DO

! Test 7: the starting vector lies in an invariant subspace of size 6, so
! that the solver must continue with new random vectors
K = 0.0_DFP
DO ii = 1, n
  K(ii, ii) = REAL(MOD(ii, 6_I4B) + 1, DFP)
END DO
CALL Compare("restart", 1_I4B, "LA", 4_I4B, 15_I4B, isLoose=.TRUE.)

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

SUBROUTINE Compare(label, mode, which, nev, ncv, isRandom, maxIter, &
                   isUserShift, isLoose)
  CHARACTER(*), INTENT(IN) :: label, which
  INTEGER(I4B), INTENT(IN) :: mode, nev, ncv
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isRandom, isUserShift, isLoose
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter

  TYPE(SymLanczos_) :: obj
  REAL(DFP) :: B(n, n), sigma, d(nev), z(n, nev), bounds(nev), dOnly(nev)
  REAL(DFP) :: d0(nev), z0(n, nev), tol, resid(n), v(n, ncv), workd(3 * n)
  REAL(DFP) :: workl(ncv * ncv + 8 * ncv), errX, errD, errZ, res, scale
  INTEGER(I4B) :: iparam(11), ipntr(11), ido, info, info0, task, ix, iy
  INTEGER(I4B) :: jj, lworkl, maxIter0, nconv, numStep
  LOGICAL(LGT) :: isSame, isShift, isStrict, select(ncv)
  CHARACTER(1) :: bmat

  maxIter0 = 300
  IF (PRESENT(maxIter)) maxIter0 = maxIter
  isShift = PRESENT(isUserShift)
  isStrict = .TRUE.
  IF (PRESENT(isLoose)) isStrict = isExact .OR. .NOT. isLoose

  bmat = "G"
  sigma = 0.0_DFP
  B = M
  SELECT CASE (mode)
  CASE (1)
    bmat = "I"
    op = K
  CASE (2)
    op = SolveDense(M, K)
  CASE (3)
    sigma = 0.5_DFP
    op = SolveDense(K - sigma * M, M)
  CASE (4)
    sigma = 0.5_DFP
    B = K
    op = SolveDense(K - sigma * M, K)
  CASE (5)
    sigma = 0.5_DFP
    op = SolveDense(K - sigma * M, K + sigma * M)
  END SELECT

  IF (PRESENT(isRandom)) THEN
    CALL Initiate(obj, n, nev, which=which, ncv=ncv, mode=mode, &
                  maxIter=maxIter0, isUserShift=isShift)
    info0 = 0
  ELSE
    CALL Initiate(obj, n, nev, which=which, ncv=ncv, mode=mode, &
                  maxIter=maxIter0, isUserShift=isShift, startVec=x0)
    info0 = 1
    resid = x0
  END IF
  obj%seed = seed
  iparam = 0
  iparam(1) = MERGE(0, 1, isShift)
  iparam(3) = maxIter0
  iparam(4) = 1
  iparam(7) = mode
  ido = 0
  tol = 0.0_DFP
  lworkl = SIZE(workl)
  isSame = .TRUE.
  errX = 0.0_DFP
  numStep = 0

  task = opt%start
  DO
    IF (task .NE. opt%done) CALL Iterate(obj, task)
    IF (ido .NE. opt%done) &
      CALL F77_SAUPD(ido, bmat, n, which, nev, tol, resid, ncv, v, n, &
                     iparam, ipntr, workd, workl, lworkl, info0)
    IF (task .EQ. opt%done .AND. ido .EQ. opt%done) EXIT
    numStep = numStep + 1

    IF (isSame) isSame = task .EQ. ido
    IF (isSame .AND. task .EQ. opt%getShifts) &
      isSame = obj%numShift .EQ. iparam(8)
    IF (isSame .AND. task .NE. opt%getShifts) THEN
      ix = ipntr(1)
      iy = ipntr(2)
      isSame = (obj%ix - 1) * n + 1 .EQ. ix .AND. &
               (obj%iy - 1) * n + 1 .EQ. iy
      scale = MAXVAL(ABS(workd(ix:ix + n - 1)))
      ! rounding errors grow with the iterations, so only the first ones
      ! count
      IF (obj%numIter .LE. 1 .OR. isExact) &
        errX = MAX(errX, MAXVAL(ABS(obj%workd(:, obj%ix) - &
                           workd(ix:ix + n - 1))) / MAX(scale, 1.0E-3_DFP))
    END IF

    SELECT CASE (task)
    CASE (opt%getShifts)
      obj%shifts(1:obj%numShift) = obj%ritz(1:obj%numShift)
    CASE (opt%applyB)
      obj%workd(:, obj%iy) = MATMUL(B, obj%workd(:, obj%ix))
    CASE (opt%applyOp, opt%applyOpInit)
      obj%workd(:, obj%iy) = MATMUL(op, obj%workd(:, obj%ix))
      IF (mode .EQ. 2) &
        obj%workd(:, obj%ix) = MATMUL(K, obj%workd(:, obj%ix))
    END SELECT

    ix = ipntr(1)
    iy = ipntr(2)
    SELECT CASE (ido)
    CASE (opt%getShifts)
      workl(ipntr(11):ipntr(11) + iparam(8) - 1) = &
        workl(ipntr(6):ipntr(6) + iparam(8) - 1)
    CASE (opt%applyB)
      workd(iy:iy + n - 1) = MATMUL(B, workd(ix:ix + n - 1))
    CASE (opt%applyOp, opt%applyOpInit)
      workd(iy:iy + n - 1) = MATMUL(op, workd(ix:ix + n - 1))
      IF (mode .EQ. 2) &
        workd(ix:ix + n - 1) = MATMUL(K, workd(ix:ix + n - 1))
    END SELECT
  END DO
  seed = obj%seed

  nconv = obj%numConverged
  IF (isStrict) THEN
    CALL OK(isSame .AND. numStep .GT. 0, label//": same tasks")
    CALL OK(errX .LE. tolStep, label//": same work vectors")
    CALL OK(obj%info .EQ. info0 .AND. nconv .EQ. iparam(5) .AND. &
            ALL([obj%numIter, obj%numOp, obj%numB, obj%numReorth] .EQ. &
                iparam([3, 9, 10, 11])), label//": same info and counters")
  END IF
  IF (nconv .EQ. 0) RETURN

  ! values without vectors, it must come first
  CALL GetEigenPairs(obj, dOnly, sigma=sigma, info=info)
  CALL OK(info .EQ. 0, label//": GetEigenPairs, values only")
  CALL GetEigenPairs(obj, d, z, sigma=sigma, bounds=bounds, info=info)
  CALL F77_SEUPD(.TRUE., "A", select, d0, z0, n, sigma, bmat, n, which, &
                 nev, tol, resid, ncv, v, n, iparam, ipntr, workd, workl, &
                 lworkl, info0)
  CALL OK(info .EQ. 0 .AND. info0 .EQ. 0, label//": GetEigenPairs")

  scale = MAXVAL(ABS(d(1:nconv)))
  errD = MAXVAL(ABS(d(1:nconv) - d0(1:nconv))) / scale
  IF (isStrict) CALL OK(errD .LE. tolEnd, label//": same eigenvalues")
  errD = MAXVAL(ABS(dOnly(1:nconv) - d(1:nconv))) / scale
  CALL OK(errD .LE. tolRes, label//": values only, same eigenvalues")

  errZ = 0.0_DFP
  res = 0.0_DFP
  DO jj = 1, nconv
    errZ = MAX(errZ, MAXVAL(ABS(z(:, jj) - z0(:, jj))))
    res = MAX(res, MAXVAL(ABS(MATMUL(K, z(:, jj)) - &
              d(jj) * MATMUL(MERGE(Identity(), M, mode .EQ. 1), z(:, jj)))))
  END DO
  IF (isStrict) &
    CALL OK(errZ .LE. tolEnd, label//": same eigenvectors")
  IF (.NOT. PRESENT(maxIter)) &
    CALL OK(res .LE. tolRes * MAX(1.0_DFP, scale), label//": residual")

  CALL GetEigenPairs(obj, d, z, info=info)
  CALL OK(info .EQ. -18, label//": second call with vectors is refused")
END SUBROUTINE Compare

PURE FUNCTION Identity() RESULT(ans)
  REAL(DFP) :: ans(n, n)
  INTEGER(I4B) :: ii
  ans = 0.0_DFP
  DO ii = 1, n
    ans(ii, ii) = 1.0_DFP
  END DO
END FUNCTION Identity

END PROGRAM main

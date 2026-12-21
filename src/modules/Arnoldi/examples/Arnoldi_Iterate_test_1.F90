!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The nonsymmetric solver side by side with ARPACK
!
! Description:
!   Both solvers run at the same time on the same problem. At each step, the
!   task and the work columns must be the same. At the end, the counters, the
!   eigenvalues, the error estimates and the eigenvectors are compared.
!
!   In some cases, rounding errors decide the path of the iteration. The two
!   codes then differ if the compilers or their options differ. These cases
!   have `isLoose`, and only their residuals are checked.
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

INTERFACE F77_NAUPD
  SUBROUTINE SNAUPD(ido, bmat, n, which, nev, tol, resid, ncv, v, ldv, &
                    iparam, ipntr, workd, workl, lworkl, info)
    IMPORT :: I4B, REAL32
    CHARACTER(*) :: bmat, which
    INTEGER(I4B) :: ido, n, nev, ncv, ldv, iparam(11), ipntr(14), lworkl, info
    REAL(REAL32) :: tol
    REAL(REAL32) :: resid(*), v(ldv, *), workd(*), workl(*)
  END SUBROUTINE SNAUPD
  SUBROUTINE DNAUPD(ido, bmat, n, which, nev, tol, resid, ncv, v, ldv, &
                    iparam, ipntr, workd, workl, lworkl, info)
    IMPORT :: I4B, REAL64
    CHARACTER(*) :: bmat, which
    INTEGER(I4B) :: ido, n, nev, ncv, ldv, iparam(11), ipntr(14), lworkl, info
    REAL(REAL64) :: tol
    REAL(REAL64) :: resid(*), v(ldv, *), workd(*), workl(*)
  END SUBROUTINE DNAUPD
END INTERFACE F77_NAUPD

INTERFACE F77_NEUPD
  SUBROUTINE SNEUPD(rvec, howmny, select, dr, di, z, ldz, sigmar, &
                    sigmai, workev, &
                    bmat, n, which, nev, tol, resid, ncv, v, ldv, iparam, &
                    ipntr, workd, workl, lworkl, info)
    IMPORT :: I4B, LGT, REAL32
    LOGICAL(LGT) :: rvec, select(*)
    CHARACTER(*) :: howmny, bmat, which
    INTEGER(I4B) :: ldz, n, nev, ncv, ldv, iparam(11), ipntr(14), lworkl, info
    REAL(REAL32) :: tol
    REAL(REAL32) :: dr(*), di(*), sigmar, sigmai, z(ldz, *), workev(*)
    REAL(REAL32) :: resid(*), v(ldv, *), workd(*), workl(*)
  END SUBROUTINE SNEUPD
  SUBROUTINE DNEUPD(rvec, howmny, select, dr, di, z, ldz, sigmar, &
                    sigmai, workev, &
                    bmat, n, which, nev, tol, resid, ncv, v, ldv, iparam, &
                    ipntr, workd, workl, lworkl, info)
    IMPORT :: I4B, LGT, REAL64
    LOGICAL(LGT) :: rvec, select(*)
    CHARACTER(*) :: howmny, bmat, which
    INTEGER(I4B) :: ldz, n, nev, ncv, ldv, iparam(11), ipntr(14), lworkl, info
    REAL(REAL64) :: tol
    REAL(REAL64) :: dr(*), di(*), sigmar, sigmai, z(ldz, *), workev(*)
    REAL(REAL64) :: resid(*), v(ldv, *), workd(*), workl(*)
  END SUBROUTINE DNEUPD
END INTERFACE F77_NEUPD

REAL(DFP), PARAMETER :: tolStep = 1.0E+4_DFP * EPSILON(1.0_DFP)
!! allowed difference of the work vectors, relative to their size
REAL(DFP), PARAMETER :: tolEnd = 1.0E+6_DFP * EPSILON(1.0_DFP)
!! allowed difference of the results
REAL(DFP), PARAMETER :: tolRes = 1.0E+6_DFP * EPSILON(1.0_DFP)
!! allowed residual
LOGICAL(LGT), PARAMETER :: isExact = .FALSE.
!! true if both codes have the same compiler options
CHARACTER(2), PARAMETER :: orders(6) = ["LM", "SM", "LR", "SR", "LI", "SI"]
COMPLEX(DFPC), PARAMETER :: shift = (0.5_DFP, 0.7_DFP)
INTEGER(I4B), PARAMETER :: n = 60
INTEGER(I4B) :: ii, mode, seed(4)
REAL(DFP) :: K(n, n), op(n, n), x0(n)
REAL(DFP) :: M(n, n)
CHARACTER(20) :: label

! ARPACK keeps its random seed between solves, so it is passed on here
seed = [1, 3, 5, 7]
CALL MakeMatrices()
x0 = [(1.0_DFP + 0.1_DFP * ii + SIN(REAL(ii * ii, DFP)), ii=1, n)]

! Test 1: standard problem, all values of which
DO ii = 1, 6
  CALL Compare("mode 1, "//orders(ii), 1_I4B, orders(ii), 4_I4B, 35_I4B, &
               isLoose=ii .GE. 5)
END DO

! Test 2: small and large bases, one eigenvalue. The two cases with maxIter
! may not converge, in ARPACK too.
CALL Compare("nev 1, ncv 3", 1_I4B, "LM", 1_I4B, 3_I4B, maxIter=300_I4B)
CALL Compare("nev 1, ncv 5", 1_I4B, "LM", 1_I4B, 5_I4B)
CALL Compare("nev 1, ncv 8", 1_I4B, "LR", 1_I4B, 8_I4B)
CALL Compare("nev 9, ncv 11", 1_I4B, "LM", 9_I4B, 11_I4B, maxIter=300_I4B)
CALL Compare("ncv = n", 1_I4B, "SR", 5_I4B, n)
CALL Compare("nev 5", 1_I4B, "LM", 5_I4B, 20_I4B)

! Test 3: random starting vector
CALL Compare("random start", 1_I4B, "LM", 4_I4B, 20_I4B, isRandom=.TRUE.)

! Test 4: maxIter reached
CALL Compare("maxIter 2", 1_I4B, "SM", 4_I4B, 9_I4B, maxIter=2_I4B)

! Test 5: shifts given by the caller
CALL Compare("user shifts", 1_I4B, "LM", 4_I4B, 20_I4B, isUserShift=.TRUE.)

! Test 6: generalized problems
DO mode = 2, 4
  DO ii = 1, 6
    WRITE (label, "(A,I0,2A)") "mode ", mode, ", ", orders(ii)
    CALL Compare(label, mode, orders(ii), 4_I4B, 40_I4B, &
                 isLoose=ii .NE. 1 .AND. ii .NE. 3)
  END DO
END DO
CALL Compare("mode 3, complex shift", 3_I4B, "LM", 4_I4B, 20_I4B, &
             isComplexShift=.TRUE.)

! Test 7: the starting vector lies in an invariant subspace of size 6, so
! that the solver must continue with new random vectors
K = 0.0_DFP
DO ii = 1, n
  K(ii, ii) = REAL(MOD(ii, 6_I4B) + 1, DFP)
END DO
CALL Compare("restart", 1_I4B, "LR", 4_I4B, 20_I4B, isLoose=.TRUE.)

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

SUBROUTINE Compare(label, mode, which, nev, ncv, isRandom, maxIter, &
                   isUserShift, isLoose, isComplexShift)
  CHARACTER(*), INTENT(IN) :: label, which
  INTEGER(I4B), INTENT(IN) :: mode, nev, ncv
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isRandom, isUserShift, isLoose
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isComplexShift
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter

  TYPE(Arnoldi_) :: obj
  COMPLEX(DFPC) :: cM(n, n), cK(n, n), sigma, x(n), y(n), value(nev + 1)
  COMPLEX(DFPC) :: valueOnly(nev + 1), value0(nev + 1)
  REAL(DFP) :: dr(nev + 1), di(nev + 1), dr0(nev + 1), di0(nev + 1)
  REAL(DFP) :: z(n, nev + 1), z0(n, nev + 1)
  REAL(DFP) :: resid(n), v(n, ncv), workd(3 * n), workev(3 * ncv)
  REAL(DFP) :: workl(3 * ncv * ncv + 6 * ncv)
  REAL(DFP) :: bounds(nev + 1), tol, errX, errD, errZ, errB, res, scale
  INTEGER(I4B) :: iparam(11), ipntr(14), ido, info, info0, task, ix, iy
  INTEGER(I4B) :: jj, lworkl, maxIter0, nconv, nev0, np, numStep
  LOGICAL(LGT) :: isSame, isShift, isStrict, isOfOp, select(ncv)
  CHARACTER(1) :: bmat

  maxIter0 = 3000
  IF (PRESENT(maxIter)) maxIter0 = maxIter
  isShift = PRESENT(isUserShift)
  isStrict = .TRUE.
  IF (PRESENT(isLoose)) isStrict = isExact .OR. .NOT. isLoose

  bmat = "G"
  sigma = 0.0_DFP
  isOfOp = .FALSE.
  cM = M
  cK = K
  SELECT CASE (mode)
  CASE (1)
    bmat = "I"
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
  nev0 = nev  ! dneupd changes it
  tol = 0.0_DFP
  lworkl = SIZE(workl)
  isSame = .TRUE.
  errX = 0.0_DFP
  numStep = 0

  task = opt%start
  DO
    IF (task .NE. opt%done) CALL Iterate(obj, task)
    IF (ido .NE. opt%done) &
      CALL F77_NAUPD(ido, bmat, n, which, nev0, tol, resid, ncv, v, n, &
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
      ! rounding errors grow with the steps, so only the first ones count
      IF (numStep .LE. 10 .OR. isExact) &
        errX = MAX(errX, MAXVAL(ABS(obj%workd(:, obj%ix) - &
                           workd(ix:ix + n - 1))) / MAX(scale, 1.0E-3_DFP))
    END IF

    SELECT CASE (task)
    CASE (opt%getShifts)
      obj%shiftr(1:obj%numShift) = obj%ritzr(1:obj%numShift)
      obj%shifti(1:obj%numShift) = obj%ritzi(1:obj%numShift)
    CASE (opt%applyB)
      obj%workd(:, obj%iy) = MATMUL(M, obj%workd(:, obj%ix))
    CASE (opt%applyOp, opt%applyOpInit)
      obj%workd(:, obj%iy) = MATMUL(op, obj%workd(:, obj%ix))
    END SELECT

    ix = ipntr(1)
    iy = ipntr(2)
    SELECT CASE (ido)
    CASE (opt%getShifts)
      np = iparam(8)
      workl(ipntr(14):ipntr(14) + np - 1) = &
        workl(ipntr(6):ipntr(6) + np - 1)
      workl(ipntr(14) + np:ipntr(14) + 2 * np - 1) = &
        workl(ipntr(7):ipntr(7) + np - 1)
    CASE (opt%applyB)
      workd(iy:iy + n - 1) = MATMUL(M, workd(ix:ix + n - 1))
    CASE (opt%applyOp, opt%applyOpInit)
      workd(iy:iy + n - 1) = MATMUL(op, workd(ix:ix + n - 1))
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
  IF (.NOT. PRESENT(maxIter)) &
    CALL OK((obj%info .EQ. 0 .AND. nconv .GE. nev) .OR. info0 .NE. 0, &
            label//": converged, if ARPACK did")
  IF (nconv .EQ. 0) RETURN

  ! values without vectors, it must come first
  CALL GetEigenPairs(obj, dr, di, sigmar=REAL(sigma, DFP), &
                     sigmai=AIMAG(sigma), info=info)
  CALL OK(info .EQ. 0, label//": GetEigenPairs, values only")
  valueOnly = CMPLX(dr, di, DFPC)
  CALL GetEigenPairs(obj, dr, di, z, sigmar=REAL(sigma, DFP), &
                     sigmai=AIMAG(sigma), bounds=bounds, info=info)
  CALL F77_NEUPD(.TRUE., "A", select, dr0, di0, z0, n, REAL(sigma, DFP), &
                 AIMAG(sigma), workev, bmat, n, which, nev0, tol, resid, &
                 ncv, v, n, iparam, ipntr, workd, workl, lworkl, info0)
  value = CMPLX(dr, di, DFPC)
  value0 = CMPLX(dr0, di0, DFPC)
  CALL OK(info .EQ. 0 .AND. info0 .EQ. 0, label//": GetEigenPairs")

  scale = MAXVAL(ABS(value(1:nconv)))
  errD = MAXVAL(ABS(value(1:nconv) - value0(1:nconv))) / scale
  IF (isStrict) CALL OK(errD .LE. tolEnd, label//": same eigenvalues")
  ! the order may differ if only the values are computed
  errD = 0.0_DFP
  DO jj = 1, nconv
    errD = MAX(errD, MINVAL(ABS(valueOnly(1:nconv) - value(jj))) / scale)
  END DO
  CALL OK(errD .LE. tolRes, label//": values only, same eigenvalues")
  ! for a complex shift, ARPACK forgets the factor rnorm
  scale = MERGE(obj%rnorm, 1.0_DFP, isOfOp)
  errB = MAXVAL(ABS(bounds(1:nconv) - scale * &
                    ABS(workl(ipntr(11):ipntr(11) + nconv - 1))))
  IF (isStrict) CALL OK(errB .LE. tolEnd, label//": same error estimates")

  scale = MAXVAL(ABS(value(1:nconv)))
  errZ = 0.0_DFP
  res = 0.0_DFP
  DO jj = 1, nconv
    errZ = MAX(errZ, MAXVAL(ABS(z(:, jj) - z0(:, jj))))
    x = GetVector(z, di, jj)
    IF (isOfOp) THEN
      y = MATMUL(op, x) - value(jj) * x
    ELSE
      y = MATMUL(cK, x) - value(jj) * MATMUL(cM, x)
    END IF
    res = MAX(res, MAXVAL(ABS(y)) / MAXVAL(ABS(x)))
  END DO
  IF (isStrict) &
    CALL OK(errZ .LE. tolEnd, label//": same eigenvectors")
  IF (.NOT. PRESENT(maxIter)) &
    CALL OK(res .LE. tolRes * MAX(1.0_DFP, scale), label//": residual")

  CALL GetEigenPairs(obj, dr, di, z, info=info)
  CALL OK(info .EQ. -18, label//": second call with vectors is refused")
END SUBROUTINE Compare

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

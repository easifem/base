!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve with procedures, for all solvers and modes
!
! Description:
!   The problem is K x = lambda M x with K = tridiag(-1, 2, -1) and
!   M = tridiag(1, 4, 1) / 6, or M = I. With c = cos(k pi / (n + 1)), its
!   eigenvalues are (2 - 2 c) / ((4 + 2 c) / 6), or 2 - 2 c.
!
!   Each mode finds the eigenvalues for which the eigenvalue of OP has the
!   largest magnitude. The test computes these from the formula.

PROGRAM main
USE Arnoldi_Method, ONLY: GetEigenPairs
USE Arnoldi_Method, ONLY: Initiate
USE ArnoldiSolve_Method, ONLY: Solve
USE ArnoldiTypes, ONLY: Arnoldi_
USE ArnoldiTypes, ONLY: ComplexArnoldi_
USE ArnoldiTypes, ONLY: SymLanczos_
USE ComplexArnoldi_Method, ONLY: GetEigenPairs
USE ComplexArnoldi_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Pi
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E+6_DFP * EPSILON(1.0_DFP)
REAL(DFP), PARAMETER :: sigma = 0.52_DFP
COMPLEX(DFPC), PARAMETER :: shift = (0.52_DFP, 0.3_DFP)
INTEGER(I4B), PARAMETER :: n = 40, nev = 4
INTEGER(I4B) :: ii, mode
REAL(DFP) :: K(n, n), M(n, n), lamK(n), lamM(n)
COMPLEX(DFPC) :: matA(n, n), matB(n, n), matS(n, n)
!! matrices of the procedures that are given to Solve
LOGICAL(LGT) :: isImagPart
!! true if SolveReal returns the imaginary part
CHARACTER(40) :: label

K = 0.0_DFP
M = 0.0_DFP
DO ii = 1, n
  K(ii, ii) = 2.0_DFP
  M(ii, ii) = 4.0_DFP / 6.0_DFP
  lamK(ii) = 2.0_DFP - 2.0_DFP * COS(ii * Pi / (n + 1))
  lamM(ii) = (4.0_DFP + 2.0_DFP * COS(ii * Pi / (n + 1))) / 6.0_DFP
  IF (ii .EQ. n) CYCLE
  K(ii, ii + 1) = -1.0_DFP
  K(ii + 1, ii) = -1.0_DFP
  M(ii, ii + 1) = 1.0_DFP / 6.0_DFP
  M(ii + 1, ii) = 1.0_DFP / 6.0_DFP
END DO

! Test 1: symmetric solver
DO mode = 1, 5
  WRITE (label, "(A,I0)") "symmetric, mode ", mode
  CALL TestSymmetric(TRIM(label), mode, .TRUE.)
END DO
CALL TestSymmetric("symmetric, mode 3 without M", 3_I4B, .FALSE.)

! Test 2: nonsymmetric solver, mode 4 has a complex shift
DO mode = 1, 4
  WRITE (label, "(A,I0)") "nonsymmetric, mode ", mode
  CALL TestReal(TRIM(label), mode, .TRUE.)
END DO
CALL TestReal("nonsymmetric, mode 3 without M", 3_I4B, .FALSE.)

! Test 3: complex solver, the matrix is multiplied by i
DO mode = 1, 3
  WRITE (label, "(A,I0)") "complex, mode ", mode
  CALL TestComplex(TRIM(label), mode, .TRUE.)
END DO
CALL TestComplex("complex, mode 3 without M", 3_I4B, .FALSE.)

! Test 4: a missing procedure, and errors of Initiate
CALL TestErrors()

CONTAINS

! inv(A) x with Gauss elimination and row pivoting
FUNCTION SolveDense(A, x) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: A(:, :), x(:)
  COMPLEX(DFPC) :: ans(SIZE(x)), W(SIZE(x), SIZE(x) + 1), row(SIZE(x) + 1)
  INTEGER(I4B) :: ii, jj, p, m
  m = SIZE(x)
  W(:, 1:m) = A
  W(:, m + 1) = x
  DO ii = 1, m
    p = ii - 1 + MAXLOC(ABS(W(ii:, ii)), 1)
    row = W(p, :)
    W(p, :) = W(ii, :)
    W(ii, :) = row / row(ii)
    DO jj = 1, m
      IF (jj .NE. ii) W(jj, :) = W(jj, :) - W(jj, ii) * W(ii, :)
    END DO
  END DO
  ans = W(:, m + 1)
END FUNCTION SolveDense

! d must hold the exact values with the largest ABS(theta)
SUBROUTINE CheckValues(label, d, exact, theta)
  CHARACTER(*), INTENT(IN) :: label
  COMPLEX(DFPC), INTENT(IN) :: d(:), exact(:), theta(:)
  REAL(DFP) :: err
  INTEGER(I4B) :: ii, jj
  LOGICAL(LGT) :: isFree(SIZE(exact))
  isFree = .TRUE.
  err = 0.0_DFP
  DO ii = 1, SIZE(d)
    jj = MAXLOC(ABS(theta), 1, mask=isFree)
    isFree(jj) = .FALSE.
    err = MAX(err, MINVAL(ABS(d - exact(jj))))
  END DO
  CALL OK(err .LT. tol, label//": exact eigenvalues")
END SUBROUTINE CheckValues

! Eigenvalues of OP
FUNCTION GetTheta(mode, lam) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: mode
  REAL(DFP), INTENT(IN) :: lam(:)
  COMPLEX(DFPC) :: ans(SIZE(lam))
  SELECT CASE (mode)
  CASE (3)
    ans = 1.0_DFP / (lam - sigma)
  CASE (4)
    ans = lam / (lam - sigma)
  CASE (5)
    ans = (lam + sigma) / (lam - sigma)
  CASE DEFAULT
    ans = lam
  END SELECT
END FUNCTION GetTheta

SUBROUTINE TestSymmetric(label, mode, isMass)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B), INTENT(IN) :: mode
  LOGICAL(LGT), INTENT(IN) :: isMass
  TYPE(SymLanczos_) :: obj
  REAL(DFP) :: d(nev), z(n, nev), mass(n, n), lam(n), err
  INTEGER(I4B) :: info, ii

  lam = lamK
  IF (mode .NE. 1 .AND. isMass) lam = lamK / lamM
  mass = M
  IF (mode .EQ. 1 .OR. .NOT. isMass) mass = GetIdentity()

  matA = K
  IF (mode .EQ. 5) matA = K + sigma * mass
  matB = mass
  IF (mode .EQ. 4) matB = K
  matS = K - sigma * mass
  IF (mode .EQ. 2) matS = mass
  isImagPart = .FALSE.

  IF (mode .EQ. 1) THEN
    CALL Initiate(obj, n, nev)
    CALL Solve(obj, applyA=ApplyAReal)
  ELSE
    CALL Initiate(obj, n, nev, mode=mode, isGeneralized=isMass)
    IF (isMass) THEN
      CALL Solve(obj, applyA=ApplyAReal, solveOp=SolveReal, &
                 applyB=ApplyBReal)
    ELSE
      CALL Solve(obj, solveOp=SolveReal)
    END IF
  END IF
  CALL OK(obj%info .EQ. 0, label//": info = 0")
  CALL GetEigenPairs(obj, d, z, sigma=sigma, info=info)
  CALL OK(info .EQ. 0 .AND. obj%numConverged .EQ. nev, &
          label//": GetEigenPairs")
  CALL CheckValues(label, CMPLX(d, 0.0_DFP, DFPC), &
                   CMPLX(lam, 0.0_DFP, DFPC), GetTheta(mode, lam))
  err = 0.0_DFP
  DO ii = 1, nev
    err = MAX(err, MAXVAL(ABS(MATMUL(K, z(:, ii)) - &
                              d(ii) * MATMUL(mass, z(:, ii)))))
  END DO
  CALL OK(err .LT. tol, label//": residual")
END SUBROUTINE TestSymmetric

SUBROUTINE TestReal(label, mode, isMass)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B), INTENT(IN) :: mode
  LOGICAL(LGT), INTENT(IN) :: isMass
  TYPE(Arnoldi_) :: obj
  REAL(DFP) :: dr(nev + 1), di(nev + 1), z(n, nev + 1), mass(n, n), lam(n)
  REAL(DFP) :: err
  COMPLEX(DFPC) :: theta(n), sigma0
  INTEGER(I4B) :: info, ii

  lam = lamK
  IF (mode .NE. 1 .AND. isMass) lam = lamK / lamM
  mass = M
  IF (mode .EQ. 1 .OR. .NOT. isMass) mass = GetIdentity()
  sigma0 = sigma
  IF (mode .EQ. 4) sigma0 = shift

  matA = K
  matB = mass
  matS = K - sigma0 * mass
  IF (mode .EQ. 2) matS = mass
  isImagPart = mode .EQ. 4

  IF (mode .EQ. 1) THEN
    CALL Initiate(obj, n, nev)
    CALL Solve(obj, applyA=ApplyAReal)
  ELSE
    CALL Initiate(obj, n, nev, mode=mode, isGeneralized=isMass)
    IF (isMass) THEN
      CALL Solve(obj, applyA=ApplyAReal, solveOp=SolveReal, &
                 applyB=ApplyBReal)
    ELSE
      CALL Solve(obj, solveOp=SolveReal)
    END IF
  END IF
  CALL OK(obj%info .EQ. 0, label//": info = 0")
  CALL GetEigenPairs(obj, dr, di, z, sigmar=REAL(sigma0, DFP), &
                     sigmai=AIMAG(sigma0), info=info)
  CALL OK(info .EQ. 0 .AND. obj%numConverged .EQ. nev, &
          label//": GetEigenPairs")

  theta = GetTheta(mode, lam)
  IF (mode .EQ. 4) THEN
    ! the eigenvalues are those of OP, so use Rayleigh quotients
    theta = AIMAG(1.0_DFP / (lam - sigma0))
    DO ii = 1, nev
      dr(ii) = DOT_PRODUCT(z(:, ii), MATMUL(K, z(:, ii))) / &
               DOT_PRODUCT(z(:, ii), MATMUL(mass, z(:, ii)))
    END DO
  END IF
  CALL CheckValues(label, CMPLX(dr(:nev), di(:nev), DFPC), &
                   CMPLX(lam, 0.0_DFP, DFPC), theta)
  err = 0.0_DFP
  DO ii = 1, nev
    err = MAX(err, MAXVAL(ABS(MATMUL(K, z(:, ii)) - &
                              dr(ii) * MATMUL(mass, z(:, ii)))))
  END DO
  CALL OK(err .LT. tol, label//": residual")
END SUBROUTINE TestReal

SUBROUTINE TestComplex(label, mode, isMass)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B), INTENT(IN) :: mode
  LOGICAL(LGT), INTENT(IN) :: isMass
  COMPLEX(DFPC), PARAMETER :: imag = (0.0_DFP, 1.0_DFP)
  TYPE(ComplexArnoldi_) :: obj
  COMPLEX(DFPC) :: d(nev), z(n, nev)
  REAL(DFP) :: mass(n, n), lam(n), err
  INTEGER(I4B) :: info, ii

  lam = lamK
  IF (mode .NE. 1 .AND. isMass) lam = lamK / lamM
  mass = M
  IF (mode .EQ. 1 .OR. .NOT. isMass) mass = GetIdentity()

  matA = imag * K
  matB = mass
  matS = imag * (K - sigma * mass)
  IF (mode .EQ. 2) matS = mass

  IF (mode .EQ. 1) THEN
    CALL Initiate(obj, n, nev)
    CALL Solve(obj, applyA=ApplyAComplex)
  ELSE
    CALL Initiate(obj, n, nev, mode=mode, isGeneralized=isMass)
    IF (isMass) THEN
      CALL Solve(obj, applyA=ApplyAComplex, solveOp=SolveComplex, &
                 applyB=ApplyBComplex)
    ELSE
      CALL Solve(obj, solveOp=SolveComplex)
    END IF
  END IF
  CALL OK(obj%info .EQ. 0, label//": info = 0")
  CALL GetEigenPairs(obj, d, z, sigma=imag * sigma, info=info)
  CALL OK(info .EQ. 0 .AND. obj%numConverged .EQ. nev, &
          label//": GetEigenPairs")
  CALL CheckValues(label, d, imag * lam, GetTheta(mode, lam))
  err = 0.0_DFP
  DO ii = 1, nev
    err = MAX(err, MAXVAL(ABS(imag * MATMUL(K, z(:, ii)) - &
                              d(ii) * MATMUL(mass, z(:, ii)))))
  END DO
  CALL OK(err .LT. tol, label//": residual")
END SUBROUTINE TestComplex

SUBROUTINE ApplyAReal(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = REAL(MATMUL(matA, x), DFP)
END SUBROUTINE ApplyAReal

SUBROUTINE ApplyBReal(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = REAL(MATMUL(matB, x), DFP)
END SUBROUTINE ApplyBReal

SUBROUTINE SolveReal(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  COMPLEX(DFPC) :: temp(n)
  temp = SolveDense(matS, CMPLX(x, 0.0_DFP, DFPC))
  y = REAL(temp, DFP)
  IF (isImagPart) y = AIMAG(temp)
END SUBROUTINE SolveReal

SUBROUTINE ApplyAComplex(x, y)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: x(:)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = MATMUL(matA, x)
END SUBROUTINE ApplyAComplex

SUBROUTINE ApplyBComplex(x, y)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: x(:)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = MATMUL(matB, x)
END SUBROUTINE ApplyBComplex

SUBROUTINE SolveComplex(x, y)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: x(:)
  COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = SolveDense(matS, x)
END SUBROUTINE SolveComplex

SUBROUTINE TestErrors()
  TYPE(SymLanczos_) :: obj
  TYPE(Arnoldi_) :: obj2
  TYPE(ComplexArnoldi_) :: obj3

  CALL Initiate(obj, n, nev)
  CALL Solve(obj)
  CALL OK(obj%info .EQ. -20, "mode 1 without applyA")
  CALL Initiate(obj, n, nev, mode=2_I4B)
  CALL Solve(obj, applyA=Copy, solveOp=Copy)
  CALL OK(obj%info .EQ. -20, "mode 2 without applyB")
  CALL Initiate(obj2, n, nev, mode=3_I4B)
  CALL Solve(obj2, applyA=Copy, applyB=Copy)
  CALL OK(obj2%info .EQ. -20, "mode 3 without solveOp")
  CALL Initiate(obj3, n, nev)
  CALL Solve(obj3)
  CALL OK(obj3%info .EQ. -20, "complex solver without applyA")
  CALL Initiate(obj, n, nev, isUserShift=.TRUE.)
  CALL Solve(obj, applyA=Copy)
  CALL OK(obj%info .EQ. -21, "shifts of the caller are refused")
  CALL Initiate(obj, n, 0_I4B)
  CALL Solve(obj)
  CALL OK(obj%info .EQ. -2, "the error of Initiate is kept")
END SUBROUTINE TestErrors

SUBROUTINE Copy(x, y)
  REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
  REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
  y = x
END SUBROUTINE Copy

PURE FUNCTION GetIdentity() RESULT(ans)
  REAL(DFP) :: ans(n, n)
  INTEGER(I4B) :: ii
  ans = 0.0_DFP
  DO ii = 1, n
    ans(ii, ii) = 1.0_DFP
  END DO
END FUNCTION GetIdentity

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Two solves that run at the same time, and wrong arguments
!
! Description:
!   ARPACK keeps its state in SAVE variables, so it can run only one solve at
!   a time. Here, the steps of two solves alternate. The matrix is
!   tridiag(b, 2, c). Its eigenvalues are
!   2 + 2 sqrt(b c) cos(k pi / (n + 1)).

PROGRAM main
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: Arnoldi_
USE Arnoldi_Method, ONLY: DEALLOCATE
USE Arnoldi_Method, ONLY: GetEigenPairs
USE Arnoldi_Method, ONLY: Initiate
USE Arnoldi_Method, ONLY: Iterate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E+6_DFP * EPSILON(1.0_DFP)

! Test 1: two solves with different sizes alternate. The first matrix has
! real eigenvalues. Those of the second one are conjugate pairs.
BLOCK
  INTEGER(I4B), PARAMETER :: n1 = 70, n2 = 50, nev = 4
  REAL(DFP), PARAMETER :: b1 = -1.1_DFP
  REAL(DFP), PARAMETER :: c1 = -0.9_DFP
  REAL(DFP), PARAMETER :: b2 = -1.1_DFP
  REAL(DFP), PARAMETER :: c2 = 0.9_DFP
  TYPE(Arnoldi_) :: a, b
  REAL(DFP) :: dr(nev + 1), di(nev + 1), z1(n1, nev + 1), z2(n2, nev + 1)
  INTEGER(I4B) :: task1, task2, info

  CALL Initiate(a, n1, nev, which="LR")
  CALL Initiate(b, n2, nev, which="LI", ncv=25_I4B)
  task1 = opt%start
  task2 = opt%start
  DO WHILE (task1 .NE. opt%done .OR. task2 .NE. opt%done)
    CALL Iterate(a, task1)
    IF (task1 .NE. opt%done) &
      CALL Multiply(b1, c1, a%workd(:, a%ix), a%workd(:, a%iy))
    CALL Iterate(b, task2)
    IF (task2 .NE. opt%done) &
      CALL Multiply(b2, c2, b%workd(:, b%ix), b%workd(:, b%iy))
  END DO
  CALL OK(a%info .EQ. 0 .AND. b%info .EQ. 0, "two solves: info = 0")

  CALL GetEigenPairs(a, dr, di, z1, info=info)
  CALL OK(info .EQ. 0 .AND. a%numConverged .EQ. nev, &
          "first solve: GetEigenPairs")
  CALL CheckValues("first solve", n1, SQRT(CMPLX(b1 * c1, 0.0_DFP, DFPC)), &
                   [1, 2, 3, 4], CMPLX(dr(:nev), di(:nev), DFPC))
  CALL OK(Residual(b1, c1, dr(:nev), di(:nev), z1) .LT. tol, &
          "first solve: residual")

  CALL GetEigenPairs(b, dr, di, z2, info=info)
  CALL OK(info .EQ. 0 .AND. b%numConverged .EQ. nev, &
          "second solve: GetEigenPairs")
  CALL CheckValues("second solve", n2, SQRT(CMPLX(b2 * c2, 0.0_DFP, DFPC)), &
                   [1, 2, n2 - 1, n2], CMPLX(dr(:nev), di(:nev), DFPC))
  CALL OK(di(1) .GT. 0.0_DFP .AND. di(1) .EQ. -di(2) .AND. &
          di(3) .GT. 0.0_DFP .AND. di(3) .EQ. -di(4), &
          "second solve: conjugate pairs, positive part first")
  CALL OK(Residual(b2, c2, dr(:nev), di(:nev), z2) .LT. tol, &
          "second solve: residual")

  CALL DEALLOCATE (a)
  CALL OK(.NOT. ALLOCATED(a%v) .AND. a%n .EQ. 0, "DEALLOCATE")
  CALL Iterate(a, task1)
  CALL OK(task1 .EQ. opt%done, "Iterate on an empty solver is done")
END BLOCK

! Test 2: wrong arguments
BLOCK
  TYPE(Arnoldi_) :: a
  REAL(DFP) :: dr(4), di(4), zeroVec(10)
  INTEGER(I4B) :: task, info

  CALL Initiate(a, 0_I4B, 1_I4B)
  CALL OK(a%info .EQ. -1, "n = 0")
  CALL Initiate(a, 10_I4B, 0_I4B)
  CALL OK(a%info .EQ. -2, "nev = 0")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=4_I4B)
  CALL OK(a%info .EQ. -3, "ncv too small")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=5_I4B)
  CALL OK(a%info .EQ. 0, "smallest ncv")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=11_I4B)
  CALL OK(a%info .EQ. -3, "ncv too large")
  CALL Initiate(a, 10_I4B, 3_I4B, maxIter=0_I4B)
  CALL OK(a%info .EQ. -4, "maxIter = 0")
  CALL Initiate(a, 10_I4B, 3_I4B, which="LA")
  CALL OK(a%info .EQ. -5, "wrong which")
  CALL Initiate(a, 10_I4B, 3_I4B, mode=5_I4B)
  CALL OK(a%info .EQ. -10, "wrong mode")
  CALL Initiate(a, 10_I4B, 3_I4B, mode=1_I4B, isGeneralized=.TRUE.)
  CALL OK(a%info .EQ. -11, "mode 1 with B")
  CALL Initiate(a, 10_I4B, 3_I4B, startVec=dr)
  CALL OK(a%info .EQ. -14, "wrong size of startVec")
  CALL Iterate(a, task)
  CALL OK(task .EQ. opt%done, "Iterate returns at once")
  CALL GetEigenPairs(a, dr, di, info=info)
  CALL OK(info .EQ. -14, "GetEigenPairs has no result")

  zeroVec = 0.0_DFP
  CALL Initiate(a, 10_I4B, 3_I4B, startVec=zeroVec)
  CALL Iterate(a, task)
  DO WHILE (task .NE. opt%done)
    a%workd(:, a%iy) = a%workd(:, a%ix)
    CALL Iterate(a, task)
  END DO
  CALL OK(a%info .EQ. -9, "zero starting vector")
END BLOCK

CONTAINS

! y = tridiag(b, 2, c) x
SUBROUTINE Multiply(b, c, x, y)
  REAL(DFP), INTENT(IN) :: b, c, x(:)
  REAL(DFP), INTENT(INOUT) :: y(:)
  INTEGER(I4B) :: n
  n = SIZE(x)
  y = 2.0_DFP * x
  y(2:) = y(2:) + b * x(:n - 1)
  y(:n - 1) = y(:n - 1) + c * x(2:)
END SUBROUTINE Multiply

! Each expected eigenvalue must be in d, and the reverse
SUBROUTINE CheckValues(label, n, root, k, d)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B), INTENT(IN) :: n, k(:)
  COMPLEX(DFPC), INTENT(IN) :: root, d(:)
  COMPLEX(DFPC) :: exact(SIZE(k))
  REAL(DFP) :: err
  INTEGER(I4B) :: ii
  exact = 2.0_DFP + 2.0_DFP * root * COS(k * Pi / (n + 1))
  err = 0.0_DFP
  DO ii = 1, SIZE(k)
    err = MAX(err, MINVAL(ABS(d - exact(ii))), MINVAL(ABS(d(ii) - exact)))
  END DO
  CALL OK(err .LT. tol, label//": exact eigenvalues")
END SUBROUTINE CheckValues

! For a pair, A (x + i y) = (dr + i di) (x + i y)
FUNCTION Residual(b, c, dr, di, z) RESULT(ans)
  REAL(DFP), INTENT(IN) :: b, c, dr(:), di(:), z(:, :)
  REAL(DFP) :: ans, y(SIZE(z, 1))
  INTEGER(I4B) :: ii
  ans = 0.0_DFP
  DO ii = 1, SIZE(dr)
    CALL Multiply(b, c, z(:, ii), y)
    y = y - dr(ii) * z(:, ii)
    IF (di(ii) .GT. 0.0_DFP) y = y + di(ii) * z(:, ii + 1)
    IF (di(ii) .LT. 0.0_DFP) y = y + di(ii) * z(:, ii - 1)
    ans = MAX(ans, MAXVAL(ABS(y)))
  END DO
END FUNCTION Residual

END PROGRAM main

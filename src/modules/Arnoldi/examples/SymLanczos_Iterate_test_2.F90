!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Two solves that run at the same time, and wrong arguments
!
! Description:
!   ARPACK keeps its state in SAVE variables, so it can run only one solve at
!   a time. Here, the steps of two solves alternate. The matrix is the 1D
!   Laplacian. Its eigenvalues are 2 - 2 cos(k pi / (n + 1)).

PROGRAM main
USE ArnoldiTypes, ONLY: opt => TypeArnoldiTaskOpt
USE ArnoldiTypes, ONLY: SymLanczos_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE SymLanczos_Method, ONLY: DEALLOCATE
USE SymLanczos_Method, ONLY: GetEigenPairs
USE SymLanczos_Method, ONLY: Initiate
USE SymLanczos_Method, ONLY: Iterate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E+5_DFP * EPSILON(1.0_DFP)

! Test 1: two solves with different sizes alternate
BLOCK
  INTEGER(I4B), PARAMETER :: n1 = 80, n2 = 50, nev = 3
  TYPE(SymLanczos_) :: a, b
  REAL(DFP) :: d1(nev), d2(nev), z1(n1, nev), z2(n2, nev)
  INTEGER(I4B) :: task1, task2, info, ii

  CALL Initiate(a, n1, nev, which="LA")
  CALL Initiate(b, n2, nev, which="SA", ncv=25_I4B)
  task1 = opt%start
  task2 = opt%start
  DO WHILE (task1 .NE. opt%done .OR. task2 .NE. opt%done)
    CALL Iterate(a, task1)
    IF (task1 .NE. opt%done) &
      CALL Laplacian(a%workd(:, a%ix), a%workd(:, a%iy))
    CALL Iterate(b, task2)
    IF (task2 .NE. opt%done) &
      CALL Laplacian(b%workd(:, b%ix), b%workd(:, b%iy))
  END DO
  CALL OK(a%info .EQ. 0 .AND. b%info .EQ. 0, "two solves: info = 0")

  CALL GetEigenPairs(a, d1, z1, info=info)
  CALL OK(info .EQ. 0, "first solve: GetEigenPairs")
  CALL OK(ALL(ABS(d1 - [(Exact(n1 - nev + ii, n1), ii=1, nev)]) .LT. tol), &
          "first solve: largest eigenvalues, ascending")
  CALL OK(Residual(d1, z1) .LT. tol, "first solve: residual")

  CALL GetEigenPairs(b, d2, z2, info=info)
  CALL OK(info .EQ. 0, "second solve: GetEigenPairs")
  CALL OK(ALL(ABS(d2 - [(Exact(ii, n2), ii=1, nev)]) .LT. tol), &
          "second solve: smallest eigenvalues, ascending")
  CALL OK(Residual(d2, z2) .LT. tol, "second solve: residual")

  CALL DEALLOCATE (a)
  CALL OK(.NOT. ALLOCATED(a%v) .AND. a%n .EQ. 0, "DEALLOCATE")
  CALL Iterate(a, task1)
  CALL OK(task1 .EQ. opt%done, "Iterate on an empty solver is done")
END BLOCK

! Test 2: wrong arguments
BLOCK
  TYPE(SymLanczos_) :: a
  REAL(DFP) :: d(3), zeroVec(10)
  INTEGER(I4B) :: task, info

  CALL Initiate(a, 0_I4B, 1_I4B)
  CALL OK(a%info .EQ. -1, "n = 0")
  CALL Initiate(a, 10_I4B, 0_I4B)
  CALL OK(a%info .EQ. -2, "nev = 0")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=3_I4B)
  CALL OK(a%info .EQ. -3, "ncv too small")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=11_I4B)
  CALL OK(a%info .EQ. -3, "ncv too large")
  CALL Initiate(a, 10_I4B, 3_I4B, maxIter=0_I4B)
  CALL OK(a%info .EQ. -4, "maxIter = 0")
  CALL Initiate(a, 10_I4B, 3_I4B, which="LR")
  CALL OK(a%info .EQ. -5, "wrong which")
  CALL Initiate(a, 10_I4B, 3_I4B, mode=6_I4B)
  CALL OK(a%info .EQ. -10, "wrong mode")
  CALL Initiate(a, 10_I4B, 3_I4B, mode=1_I4B, isGeneralized=.TRUE.)
  CALL OK(a%info .EQ. -11, "mode 1 with B")
  CALL Initiate(a, 10_I4B, 1_I4B, which="BE")
  CALL OK(a%info .EQ. -13, "one value from both ends")
  CALL Initiate(a, 10_I4B, 3_I4B, startVec=d)
  CALL OK(a%info .EQ. -14, "wrong size of startVec")
  CALL Iterate(a, task)
  CALL OK(task .EQ. opt%done, "Iterate returns at once")
  CALL GetEigenPairs(a, d, info=info)
  CALL OK(info .EQ. -14, "GetEigenPairs has no result")

  zeroVec = 0.0_DFP
  CALL Initiate(a, 10_I4B, 3_I4B, startVec=zeroVec)
  CALL Iterate(a, task)
  DO WHILE (task .NE. opt%done)
    CALL Laplacian(a%workd(:, a%ix), a%workd(:, a%iy))
    CALL Iterate(a, task)
  END DO
  CALL OK(a%info .EQ. -9, "zero starting vector")
END BLOCK

CONTAINS

SUBROUTINE Laplacian(x, y)
  REAL(DFP), INTENT(IN) :: x(:)
  REAL(DFP), INTENT(INOUT) :: y(:)
  INTEGER(I4B) :: n
  n = SIZE(x)
  y = 2.0_DFP * x
  y(2:) = y(2:) - x(:n - 1)
  y(:n - 1) = y(:n - 1) - x(2:)
END SUBROUTINE Laplacian

PURE ELEMENTAL FUNCTION Exact(k, n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: k, n
  REAL(DFP) :: ans
  ans = 2.0_DFP - 2.0_DFP * COS(k * Pi / (n + 1))
END FUNCTION Exact

FUNCTION Residual(d, z) RESULT(ans)
  REAL(DFP), INTENT(IN) :: d(:), z(:, :)
  REAL(DFP) :: ans, y(SIZE(z, 1))
  INTEGER(I4B) :: ii
  ans = 0.0_DFP
  DO ii = 1, SIZE(d)
    CALL Laplacian(z(:, ii), y)
    ans = MAX(ans, MAXVAL(ABS(y - d(ii) * z(:, ii))))
  END DO
END FUNCTION Residual

END PROGRAM main

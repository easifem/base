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
USE ArnoldiTypes, ONLY: ComplexArnoldi_
USE ComplexArnoldi_Method, ONLY: DEALLOCATE
USE ComplexArnoldi_Method, ONLY: GetEigenPairs
USE ComplexArnoldi_Method, ONLY: Initiate
USE ComplexArnoldi_Method, ONLY: Iterate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E+6_DFP * EPSILON(1.0_DFP)

! Test 1: two solves with different sizes alternate. The first matrix has
! real eigenvalues. Those of the second one are on a line in the plane.
BLOCK
  INTEGER(I4B), PARAMETER :: n1 = 70, n2 = 50, nev = 4
  COMPLEX(DFPC), PARAMETER :: b1 = (-1.0_DFP, 0.1_DFP)
  COMPLEX(DFPC), PARAMETER :: c1 = (-1.0_DFP, -0.1_DFP)
  COMPLEX(DFPC), PARAMETER :: b2 = (-1.0_DFP, 0.1_DFP)
  COMPLEX(DFPC), PARAMETER :: c2 = (0.0_DFP, 1.0_DFP)
  TYPE(ComplexArnoldi_) :: a, b
  COMPLEX(DFPC) :: d1(nev), d2(nev), z1(n1, nev), z2(n2, nev)
  INTEGER(I4B) :: task1, task2, info

  CALL Initiate(a, n1, nev, which="LR")
  CALL Initiate(b, n2, nev, which="LM", ncv=25_I4B)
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

  CALL GetEigenPairs(a, d1, z1, info=info)
  CALL OK(info .EQ. 0 .AND. a%numConverged .EQ. nev, &
          "first solve: GetEigenPairs")
  CALL CheckValues("first solve", n1, SQRT(b1 * c1), [1, 2, 3, 4], d1)
  CALL OK(Residual(b1, c1, d1, z1) .LT. tol, "first solve: residual")

  CALL GetEigenPairs(b, d2, z2, info=info)
  CALL OK(info .EQ. 0 .AND. b%numConverged .EQ. nev, &
          "second solve: GetEigenPairs")
  CALL CheckMembers("second solve", n2, SQRT(b2 * c2), d2)
  CALL OK(Residual(b2, c2, d2, z2) .LT. tol, "second solve: residual")

  CALL DEALLOCATE (a)
  CALL OK(.NOT. ALLOCATED(a%v) .AND. a%n .EQ. 0, "DEALLOCATE")
  CALL Iterate(a, task1)
  CALL OK(task1 .EQ. opt%done, "Iterate on an empty solver is done")
END BLOCK

! Test 2: wrong arguments
BLOCK
  TYPE(ComplexArnoldi_) :: a
  COMPLEX(DFPC) :: d(3), zeroVec(10)
  INTEGER(I4B) :: task, info

  CALL Initiate(a, 0_I4B, 1_I4B)
  CALL OK(a%info .EQ. -1, "n = 0")
  CALL Initiate(a, 10_I4B, 0_I4B)
  CALL OK(a%info .EQ. -2, "nev = 0")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=3_I4B)
  CALL OK(a%info .EQ. -3, "ncv too small")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=4_I4B)
  CALL OK(a%info .EQ. 0, "smallest ncv")
  CALL Initiate(a, 10_I4B, 3_I4B, ncv=11_I4B)
  CALL OK(a%info .EQ. -3, "ncv too large")
  CALL Initiate(a, 10_I4B, 3_I4B, maxIter=0_I4B)
  CALL OK(a%info .EQ. -4, "maxIter = 0")
  CALL Initiate(a, 10_I4B, 3_I4B, which="LA")
  CALL OK(a%info .EQ. -5, "wrong which")
  CALL Initiate(a, 10_I4B, 3_I4B, mode=4_I4B)
  CALL OK(a%info .EQ. -10, "wrong mode")
  CALL Initiate(a, 10_I4B, 3_I4B, mode=1_I4B, isGeneralized=.TRUE.)
  CALL OK(a%info .EQ. -11, "mode 1 with B")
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
    a%workd(:, a%iy) = a%workd(:, a%ix)
    CALL Iterate(a, task)
  END DO
  CALL OK(a%info .EQ. -9, "zero starting vector")
END BLOCK

CONTAINS

! y = tridiag(b, 2, c) x
SUBROUTINE Multiply(b, c, x, y)
  COMPLEX(DFPC), INTENT(IN) :: b, c, x(:)
  COMPLEX(DFPC), INTENT(INOUT) :: y(:)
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

! d must hold the eigenvalues with the largest magnitude
SUBROUTINE CheckMembers(label, n, root, d)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B), INTENT(IN) :: n
  COMPLEX(DFPC), INTENT(IN) :: root, d(:)
  COMPLEX(DFPC) :: exact(n)
  INTEGER(I4B) :: k(SIZE(d)), ii
  LOGICAL :: isFree(n)
  exact = 2.0_DFP + 2.0_DFP * root * COS([(ii, ii=1, n)] * Pi / (n + 1))
  isFree = .TRUE.
  DO ii = 1, SIZE(d)
    k(ii) = MAXLOC(ABS(exact), 1, mask=isFree)
    isFree(k(ii)) = .FALSE.
  END DO
  CALL CheckValues(label, n, root, k, d)
END SUBROUTINE CheckMembers

FUNCTION Residual(b, c, d, z) RESULT(ans)
  COMPLEX(DFPC), INTENT(IN) :: b, c, d(:), z(:, :)
  COMPLEX(DFPC) :: y(SIZE(z, 1))
  REAL(DFP) :: ans
  INTEGER(I4B) :: ii
  ans = 0.0_DFP
  DO ii = 1, SIZE(d)
    CALL Multiply(b, c, z(:, ii), y)
    ans = MAX(ans, MAXVAL(ABS(y - d(ii) * z(:, ii))))
  END DO
END FUNCTION Residual

END PROGRAM main

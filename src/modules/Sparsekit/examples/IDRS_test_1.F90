!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a nonsymmetric system with IDRS
!
! Description:
!   The matrix is tridiagonal and nonsymmetric. Without rounding errors,
!   IDR(s) needs at most n + n/s products after the first one. The test
!   checks this limit for several s, a diagonal preconditioner, the error
!   codes, a skew-symmetric matrix, all 2 by 2 matrices with the entries -1,
!   0 and 1, a tolerance that is too small, and two solves at the same time.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: IDRS
USE Sparsekit, ONLY: SolverState_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 40
INTEGER(I4B), PARAMETER :: nwork = (3 * n + 4) * n + n * (n + 2)
INTEGER(I4B), PARAMETER :: ss(5) = [1, 2, 4, 8, n]
REAL(DFP) :: a(3 * n), x(n), rhs(n), diag(n)
INTEGER(I4B) :: ja(3 * n), ia(n + 1), ii, jj, nnz, code
LOGICAL(LGT) :: isok
CHARACTER(6) :: name

! data of one solve
TYPE :: Data_
  TYPE(SolverState_) :: state
  INTEGER(I4B) :: ipar(16)
  REAL(DFP) :: fpar(16), w(nwork), sol(n)
END TYPE Data_

TYPE(Data_) :: s1, s2, s3

CALL SetMatrix(-1.5_DFP, 3.0_DFP, -0.5_DFP)
x = [(1.0_DFP + MOD(ii, 3), ii=1, n)]
CALL CSRMatVec(n, x, rhs, a(1:nnz), ja(1:nnz), ia)
diag = [(1.0_DFP + 0.1_DFP * MOD(ii, 5), ii=1, n)]

! Test 1: the solution, the residual norm, and the number of products. The
! first and the last product compute the residual
DO ii = 1, SIZE(ss)
  WRITE (name, "(A,I2)") "s = ", ss(ii)
  CALL Start(s1, 0_I4B, ss(ii))
  CALL Run(s1)
  CALL OK(s1%ipar(1) .EQ. 0, name//": converged")
  CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-9_DFP), name//": solution")
  CALL OK(s1%ipar(7) .LE. n + n / ss(ii) + 2, name//": products")
  CALL OK(ABS(s1%fpar(5) - GetResidual(s1%sol)) .LT. 1.0E-13_DFP * &
          NORM2(rhs), name//": fpar(5) is the residual of A x = b")
END DO

! Test 2: diagonal preconditioner. The side has no effect
DO ii = 1, 3
  CALL Start(s1, ii, 4_I4B)
  CALL Run(s1)
  IF (ii .EQ. 1) s2 = s1
  CALL OK(s1%ipar(1) .EQ. 0, "diagonal: converged")
  CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-9_DFP), "diagonal: solution")
  CALL OK(ALL(s1%sol .EQ. s2%sol), "diagonal: side has no effect")
END DO

! Test 3: exact initial guess
CALL Start(s1, 1_I4B, 4_I4B)
s1%sol = x
CALL Run(s1)
CALL OK(s1%ipar(1) .EQ. 0 .AND. s1%ipar(7) .EQ. 1, "exact guess")

! Test 4: s is 4 if ipar(5) is 0, and s is at most n
CALL Start(s1, 1_I4B, 0_I4B)
CALL Run(s1)
CALL OK(ALL(s1%sol .EQ. s2%sol), "ipar(5) = 0: same as s = 4")
CALL Start(s1, 0_I4B, n)
CALL Run(s1)
CALL Start(s2, 0_I4B, 10 * n)
CALL Run(s2)
CALL OK(ALL(s1%sol .EQ. s2%sol), "ipar(5) > n: same as s = n")

! Test 5: limit of the products, and small work array
CALL Start(s1, 1_I4B, 4_I4B)
s1%ipar(6) = 7
CALL Run(s1)
CALL OK(s1%ipar(1) .EQ. -1 .AND. s1%ipar(7) .EQ. 7, "too many products")
CALL Start(s1, 1_I4B, 4_I4B)
s1%ipar(4) = 16 * n + 23
CALL Run(s1)
CALL OK(s1%ipar(1) .EQ. -2 .AND. s1%ipar(4) .EQ. 16 * n + 24, "small w")

! Test 6: other convergence tests
DO ii = -2, -1
  CALL Start(s1, 1_I4B, 4_I4B)
  s1%ipar(3) = ii
  CALL Run(s1)
  CALL OK(s1%ipar(1) .EQ. 0, "test of the change: converged")
  CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-6_DFP), &
          "test of the change: solution")
END DO
CALL Start(s1, 1_I4B, 4_I4B)
s1%ipar(3) = 999
CALL Run(s1)
CALL OK(s1%ipar(1) .EQ. 0, "ipar(3) = 999: converged")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-9_DFP), "ipar(3) = 999: solution")

! Test 7: two solves at the same time, each with its own state
CALL Start(s1, 1_I4B, 4_I4B)
CALL Run(s1)
CALL Start(s2, 1_I4B, 4_I4B)
CALL Start(s3, 0_I4B, 2_I4B)
s3%sol = 5.0_DFP
twoSolves: DO
  CALL IDRS(n, rhs, s2%sol, s2%ipar, s2%fpar, s2%w, s2%state)
  IF (s2%ipar(1) .LE. 0) EXIT twoSolves
  CALL DoTask(s2)
  IF (s3%ipar(1) .LT. 0) CYCLE twoSolves
  CALL IDRS(n, rhs, s3%sol, s3%ipar, s3%fpar, s3%w, s3%state)
  CALL DoTask(s3)
END DO twoSolves
CALL OK(s2%ipar(1) .EQ. 0 .AND. ALL(s1%sol .EQ. s2%sol), &
        "two solves at the same time: same solution")

! Test 8: a tolerance that is smaller than the rounding errors, without a
! limit of the products. The routine must stop
CALL Start(s1, 0_I4B, 4_I4B)
s1%ipar(6) = 0
s1%fpar(1) = 1.0E-20_DFP
CALL Run(s1)
CALL OK(s1%ipar(1) .EQ. -10, "too small tolerance: error code")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-12_DFP), &
        "too small tolerance: solution")

! Test 9: a skew-symmetric matrix. Then z and A z are orthogonal. With
! s = 1, the method is very slow here
CALL SetMatrix(-1.0_DFP, 0.0_DFP, 1.0_DFP)
CALL CSRMatVec(n, x, rhs, a(1:nnz), ja(1:nnz), ia)
DO ii = 2, 4
  CALL Start(s1, 0_I4B, ii)
  CALL Run(s1)
  CALL OK(s1%ipar(1) .EQ. 0 .AND. &
          ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "skew-symmetric matrix")
END DO

! Test 10: all 2 by 2 matrices with the entries -1, 0 and 1. The other rows
! are those of the unit matrix
isok = .TRUE.
rhs = 1.0_DFP
rhs(2) = 2.0_DFP
DO code = 0, 80
  nnz = 4
  DO jj = 1, 4
    a(jj) = REAL(MOD(code / 3**(jj - 1), 3) - 1, DFP)
  END DO
  ja(1:4) = [1, 2, 1, 2]
  ia(1:3) = [1, 3, 5]
  DO jj = 3, n
    nnz = nnz + 1
    a(nnz) = 1.0_DFP
    ja(nnz) = jj
    ia(jj + 1) = nnz + 1
  END DO
  DO ii = 1, 3
    CALL Start(s1, 0_I4B, ii)
    s1%fpar(1) = 1.0E-10_DFP
    CALL Run(s1)
    ! a regular matrix needs a solution. A singular one can give an error
    IF (a(1) * a(4) .NE. a(2) * a(3)) isok = isok .AND. s1%ipar(1) .EQ. 0
    IF (s1%ipar(1) .EQ. 0) isok = isok .AND. &
      GetResidual(s1%sol) .LE. 1.0E-9_DFP * NORM2(rhs)
  END DO
END DO
CALL OK(isok, "all 2 by 2 matrices")

CONTAINS

! tridiag(lower, d, upper)
SUBROUTINE SetMatrix(lower, d, upper)
  REAL(DFP), INTENT(IN) :: lower, d, upper
  INTEGER(I4B) :: i, j

  nnz = 0
  ia(1) = 1
  DO i = 1, n
    DO j = MAX(i - 1, 1), MIN(i + 1, n)
      nnz = nnz + 1
      ja(nnz) = j
      a(nnz) = d
      IF (j .LT. i) a(nnz) = lower
      IF (j .GT. i) a(nnz) = upper
    END DO
    ia(i + 1) = nnz + 1
  END DO
END SUBROUTINE SetMatrix

SUBROUTINE Start(obj, side, s)
  TYPE(Data_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: side, s

  obj%ipar = 0
  obj%fpar = 0.0_DFP
  obj%ipar(2) = side
  obj%ipar(3) = 2
  obj%ipar(4) = nwork
  obj%ipar(5) = s
  obj%ipar(6) = 1000
  obj%fpar(1) = 1.0E-12_DFP
  obj%sol = 0.0_DFP
END SUBROUTINE Start

! the preconditioner is the diagonal
SUBROUTINE DoTask(obj)
  TYPE(Data_), INTENT(INOUT) :: obj
  REAL(DFP) :: u(n), v(n)
  INTEGER(I4B) :: ix, iy

  IF (obj%ipar(1) .LE. 0) RETURN

  ix = obj%ipar(8)
  iy = obj%ipar(9)
  IF (obj%ipar(1) .EQ. 10) THEN
    v = obj%sol + obj%w(ix:ix + n - 1)
    obj%ipar(11) = MERGE(1, 0, GetResidual(v) .LE. 1.0E-12_DFP * NORM2(rhs))
    RETURN
  END IF

  u = obj%w(ix:ix + n - 1)
  IF (obj%ipar(1) .EQ. 1) THEN
    CALL CSRMatVec(n, u, v, a(1:nnz), ja(1:nnz), ia)
  ELSE
    v = u / diag
  END IF
  obj%w(iy:iy + n - 1) = v
END SUBROUTINE DoTask

SUBROUTINE Run(obj)
  TYPE(Data_), INTENT(INOUT) :: obj

  solveLoop: DO
    CALL IDRS(n, rhs, obj%sol, obj%ipar, obj%fpar, obj%w, obj%state)
    IF (obj%ipar(1) .LE. 0) EXIT solveLoop
    CALL DoTask(obj)
  END DO solveLoop
END SUBROUTINE Run

FUNCTION GetResidual(y) RESULT(ans)
  REAL(DFP), INTENT(IN) :: y(n)
  REAL(DFP) :: ans, v(n)

  CALL CSRMatVec(n, y, v, a(1:nnz), ja(1:nnz), ia)
  ans = NORM2(rhs - v)
END FUNCTION GetResidual

END PROGRAM main

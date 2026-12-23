!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a system with the preconditioned conjugate gradient method
!
! Description:
!   The matrix is tridiag(-1, 2, -1) with the rows and columns scaled by a
!   vector, so it is symmetric positive definite with a large condition
!   number. The preconditioners are the diagonal and the exact inverse, which
!   comes from ILU0. The test also checks two solves at the same time, and
!   the convergence test of the caller.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CG
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: ILU0
USE Sparsekit, ONLY: LUSolve
USE Sparsekit, ONLY: PCG
USE Sparsekit, ONLY: SolverState_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 40
REAL(DFP) :: a(3 * n), x(n), rhs(n), scale(n), diag(n), alu(4 * n)
INTEGER(I4B) :: ja(3 * n), ia(n + 1), jlu(4 * n), ju(n), iw(n), ierr
INTEGER(I4B) :: ii, jj, nnz

! data of one solve
TYPE :: Data_
  TYPE(SolverState_) :: state
  INTEGER(I4B) :: ipar(16)
  REAL(DFP) :: fpar(16), w(5 * n), sol(n)
END TYPE Data_

TYPE(Data_) :: s1, s2, s3

scale = [(10.0_DFP**MOD(ii, 4), ii=1, n)]
nnz = 0
ia(1) = 1
DO ii = 1, n
  DO jj = MAX(ii - 1, 1), MIN(ii + 1, n)
    nnz = nnz + 1
    ja(nnz) = jj
    a(nnz) = scale(ii) * scale(jj) * MERGE(2.0_DFP, -1.0_DFP, ii .EQ. jj)
  END DO
  ia(ii + 1) = nnz + 1
  diag(ii) = 2.0_DFP * scale(ii)**2
END DO
x = [(1.0_DFP + MOD(ii, 3), ii=1, n)]
CALL CSRMatVec(n, x, rhs, a(1:nnz), ja(1:nnz), ia)
CALL ILU0(n, a(1:nnz), ja(1:nnz), ia, alu, jlu, ju, iw, ierr)
CALL OK(ierr .EQ. 0, "ilu0")

! Test 1: no preconditioner, same as CG. Compare only the first steps,
! because the condition number of the matrix amplifies rounding errors
CALL Start(s1, 0_I4B)
CALL Start(s2, 0_I4B)
DO ii = 1, 4
  CALL PCG(n, rhs, s1%sol, s1%ipar, s1%fpar, s1%w, s1%state)
  CALL CG(n, rhs, s2%sol, s2%ipar, s2%fpar, s2%w, s2%state)
  CALL DoTask(s1, 0_I4B)
  CALL DoTask(s2, 0_I4B)
END DO
CALL OK(ABS(s1%fpar(5) - s2%fpar(5)) .LE. 1.0E-10_DFP * s2%fpar(5), &
        "no preconditioner: residual norm of CG")

! Test 2: diagonal preconditioner
CALL Start(s1, 1_I4B)
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0, "diagonal: converged")
CALL OK(s1%ipar(7) .LE. n + 2, "diagonal: at most n steps")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "diagonal: solution")
CALL OK(ABS(s1%fpar(5) - GetResidual(s1%sol)) .LT. 1.0E-10_DFP * &
        NORM2(rhs), "diagonal: fpar(5) is the residual of A x = b")

! Test 3: exact preconditioner. All values of ipar(2) give the same solve
DO jj = 1, 3
  CALL Start(s1, jj)
  CALL Run(s1, 2_I4B)
  CALL OK(s1%ipar(1) .EQ. 0 .AND. s1%ipar(7) .LE. 3, &
          "exact: one or two steps")
  CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "exact: solution")
END DO

! Test 4: exact initial guess
CALL Start(s1, 1_I4B)
s1%sol = x
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0 .AND. s1%ipar(7) .EQ. 1, "exact guess")

! Test 5: negative preconditioner
CALL Start(s1, 1_I4B)
CALL Run(s1, 3_I4B)
CALL OK(s1%ipar(1) .EQ. -3, "negative preconditioner")

! Test 6: limit of the products, and small work array
CALL Start(s1, 1_I4B)
s1%ipar(6) = 4
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. -1 .AND. s1%ipar(7) .EQ. 4, "too many products")
CALL Start(s1, 1_I4B)
s1%ipar(4) = 5 * n - 1
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. -2 .AND. s1%ipar(4) .EQ. 5 * n, "small w")

! Test 7: norm of the change in the solution
CALL Start(s1, 1_I4B)
s1%ipar(3) = -1
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0, "ipar(3) = -1: converged")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-6_DFP), "ipar(3) = -1: solution")

! Test 8: the caller does the convergence test
CALL Start(s1, 1_I4B)
s1%ipar(3) = 999
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0, "ipar(3) = 999: converged")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "ipar(3) = 999: solution")

! Test 9: two solves at the same time, each with its own state
CALL Start(s1, 1_I4B)
CALL Run(s1, 1_I4B)
CALL Start(s2, 1_I4B)
CALL Start(s3, 1_I4B)
s3%sol = 5.0_DFP
twoSolves: DO
  IF (s2%ipar(1) .GE. 0) THEN
    CALL PCG(n, rhs, s2%sol, s2%ipar, s2%fpar, s2%w, s2%state)
    CALL DoTask(s2, 1_I4B)
  END IF
  IF (s2%ipar(1) .LE. 0) EXIT twoSolves
  IF (s3%ipar(10) .NE. -1) THEN
    CALL PCG(n, rhs, s3%sol, s3%ipar, s3%fpar, s3%w, s3%state)
    CALL DoTask(s3, 1_I4B)
    IF (s3%ipar(1) .LE. 0) s3%ipar(10) = -1
  END IF
END DO twoSolves
CALL OK(s2%ipar(1) .EQ. 0 .AND. ALL(s1%sol .EQ. s2%sol), &
        "two solves at the same time: same solution")

CONTAINS

SUBROUTINE Start(obj, side)
  TYPE(Data_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: side

  obj%ipar = 0
  obj%fpar = 0.0_DFP
  obj%ipar(2) = side
  obj%ipar(3) = 2
  obj%ipar(4) = 5 * n
  obj%ipar(6) = 1000
  obj%fpar(1) = 1.0E-13_DFP
  obj%sol = 0.0_DFP
END SUBROUTINE Start

! kind is 1 for the diagonal, 2 for ILU0 and 3 for the negative diagonal
SUBROUTINE DoTask(obj, kind)
  TYPE(Data_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: kind
  REAL(DFP) :: u(n), v(n)
  INTEGER(I4B) :: ix, iy

  IF (obj%ipar(1) .LE. 0) RETURN

  ix = obj%ipar(8)
  iy = obj%ipar(9)
  IF (obj%ipar(1) .EQ. 10) THEN
    v = obj%sol + obj%w(ix:ix + n - 1)
    obj%ipar(11) = MERGE(1, 0, GetResidual(v) .LE. 1.0E-13_DFP * NORM2(rhs))
    RETURN
  END IF

  u = obj%w(ix:ix + n - 1)
  IF (obj%ipar(1) .EQ. 1) THEN
    CALL CSRMatVec(n, u, v, a(1:nnz), ja(1:nnz), ia)
  ELSE IF (kind .EQ. 1) THEN
    v = u / diag
  ELSE IF (kind .EQ. 2) THEN
    CALL LUSolve(n, u, v, alu, jlu, ju)
  ELSE
    v = -u / diag
  END IF
  obj%w(iy:iy + n - 1) = v
END SUBROUTINE DoTask

SUBROUTINE Run(obj, kind)
  TYPE(Data_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: kind

  solveLoop: DO
    CALL PCG(n, rhs, obj%sol, obj%ipar, obj%fpar, obj%w, obj%state)
    IF (obj%ipar(1) .LE. 0) EXIT solveLoop
    CALL DoTask(obj, kind)
  END DO solveLoop
END SUBROUTINE Run

FUNCTION GetResidual(y) RESULT(ans)
  REAL(DFP), INTENT(IN) :: y(n)
  REAL(DFP) :: ans, v(n)

  CALL CSRMatVec(n, y, v, a(1:nnz), ja(1:nnz), ia)
  ans = NORM2(rhs - v)
END FUNCTION GetResidual

END PROGRAM main

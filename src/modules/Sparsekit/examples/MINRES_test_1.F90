!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a symmetric indefinite system with MINRES
!
! Description:
!   The matrix is tridiag(-1, 1, -1). It is symmetric and has positive and
!   negative eigenvalues. Without a preconditioner, MINRES must give the same
!   solution as GMRES without restart after the same number of products. The
!   test also checks a diagonal preconditioner, the error codes, a singular
!   matrix, and two solves at the same time.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: GMRES
USE Sparsekit, ONLY: MINRES
USE Sparsekit, ONLY: SolverState_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 40
INTEGER(I4B), PARAMETER :: nwork = (n + 3) * (n + 2) + (n + 1) * n / 2
REAL(DFP) :: a(3 * n), x(n), rhs(n), diag(n), res0
INTEGER(I4B) :: ja(3 * n), ia(n + 1), ii, nnz
LOGICAL(LGT) :: isok

! data of one solve
TYPE :: Data_
  TYPE(SolverState_) :: state
  INTEGER(I4B) :: ipar(16)
  REAL(DFP) :: fpar(16), w(nwork), sol(n)
END TYPE Data_

TYPE(Data_) :: s1, s2, s3

CALL SetMatrix(1.0_DFP)
x = [(1.0_DFP + MOD(ii, 3), ii=1, n)]
CALL CSRMatVec(n, x, rhs, a(1:nnz), ja(1:nnz), ia)
diag = [(1.0_DFP + MOD(ii, 5), ii=1, n)]

! Test 1: same as GMRES after a fixed number of products. The residual norm
! must not increase
isok = .TRUE.
res0 = HUGE(res0)
DO ii = 3, 21, 3
  CALL Start(s1, 0_I4B)
  s1%ipar(6) = ii
  CALL Run(s1, 1_I4B)
  CALL Start(s2, 0_I4B)
  s2%ipar(6) = ii
  gmresLoop: DO
    CALL GMRES(n, rhs, s2%sol, s2%ipar, s2%fpar, s2%w, s2%state)
    IF (s2%ipar(1) .LE. 0) EXIT gmresLoop
    CALL DoTask(s2, 1_I4B)
  END DO gmresLoop
  isok = isok .AND. s1%ipar(7) .EQ. s2%ipar(7) .AND. &
         ALL(ABS(s1%sol - s2%sol) .LT. 1.0E-9_DFP) .AND. &
         GetResidual(s1%sol) .LE. res0 * (1.0_DFP + 1.0E-9_DFP)
  res0 = GetResidual(s1%sol)
END DO
CALL OK(isok, "no preconditioner: same as GMRES")

! Test 2: converged solution, without and with a preconditioner
CALL Start(s1, 0_I4B)
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0, "no preconditioner: converged")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "no preconditioner: solution")
DO ii = 1, 3
  CALL Start(s1, ii)
  CALL Run(s1, 1_I4B)
  CALL OK(s1%ipar(1) .EQ. 0, "diagonal: converged")
  CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "diagonal: solution")
  CALL OK(ABS(s1%fpar(5) - GetResidual(s1%sol)) .LT. 1.0E-11_DFP * &
          NORM2(rhs), "diagonal: fpar(5) is the residual of A x = b")
END DO

! Test 3: exact initial guess
CALL Start(s1, 1_I4B)
s1%sol = x
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0 .AND. s1%ipar(7) .EQ. 1, "exact guess")

! Test 4: preconditioner that is not positive definite
CALL Start(s1, 1_I4B)
CALL Run(s1, 2_I4B)
CALL OK(s1%ipar(1) .EQ. -3, "negative preconditioner")

! Test 5: limit of the products, and small work array
CALL Start(s1, 1_I4B)
s1%ipar(6) = 4
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. -1 .AND. s1%ipar(7) .EQ. 4, "too many products")
CALL Start(s1, 1_I4B)
s1%ipar(4) = 9 * n - 1
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. -2 .AND. s1%ipar(4) .EQ. 9 * n, "small w")

! Test 6: other convergence tests
CALL Start(s1, 1_I4B)
s1%ipar(3) = -1
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0, "ipar(3) = -1: converged")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-6_DFP), "ipar(3) = -1: solution")
CALL Start(s1, 1_I4B)
s1%ipar(3) = 999
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0, "ipar(3) = 999: converged")
CALL OK(ALL(ABS(s1%sol - x) .LT. 1.0E-8_DFP), "ipar(3) = 999: solution")

! Test 7: two solves at the same time, each with its own state
CALL Start(s1, 1_I4B)
CALL Run(s1, 1_I4B)
CALL Start(s2, 1_I4B)
CALL Start(s3, 0_I4B)
s3%sol = 5.0_DFP
twoSolves: DO
  CALL MINRES(n, rhs, s2%sol, s2%ipar, s2%fpar, s2%w, s2%state)
  IF (s2%ipar(1) .LE. 0) EXIT twoSolves
  CALL DoTask(s2, 1_I4B)
  CALL MINRES(n, rhs, s3%sol, s3%ipar, s3%fpar, s3%w, s3%state)
  CALL DoTask(s3, 1_I4B)
END DO twoSolves
CALL OK(s2%ipar(1) .EQ. 0 .AND. ALL(s1%sol .EQ. s2%sol), &
        "two solves at the same time: same solution")

! Test 8: a singular matrix, and a right-hand side with a solution. The
! constant vector is in the null space
CALL SetMatrix(2.0_DFP)
a(1) = 1.0_DFP
a(nnz) = 1.0_DFP
CALL CSRMatVec(n, x, rhs, a(1:nnz), ja(1:nnz), ia)
CALL Start(s1, 0_I4B)
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .EQ. 0 .AND. GetResidual(s1%sol) .LT. 1.0E-10_DFP, &
        "singular matrix: a solution")

! Test 9: a right-hand side without a solution
rhs = 1.0_DFP
CALL Start(s1, 0_I4B)
CALL Run(s1, 1_I4B)
CALL OK(s1%ipar(1) .LT. 0, "singular matrix: no solution")

CONTAINS

! tridiag(-1, d, -1)
SUBROUTINE SetMatrix(d)
  REAL(DFP), INTENT(IN) :: d
  INTEGER(I4B) :: i, j

  nnz = 0
  ia(1) = 1
  DO i = 1, n
    DO j = MAX(i - 1, 1), MIN(i + 1, n)
      nnz = nnz + 1
      ja(nnz) = j
      a(nnz) = MERGE(d, -1.0_DFP, i .EQ. j)
    END DO
    ia(i + 1) = nnz + 1
  END DO
END SUBROUTINE SetMatrix

SUBROUTINE Start(obj, side)
  TYPE(Data_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: side

  obj%ipar = 0
  obj%fpar = 0.0_DFP
  obj%ipar(2) = side
  obj%ipar(3) = 2
  obj%ipar(4) = nwork
  obj%ipar(5) = n
  obj%ipar(6) = 1000
  obj%fpar(1) = 1.0E-12_DFP
  obj%sol = 0.0_DFP
END SUBROUTINE Start

! kind is 1 for the diagonal, and 2 for the negative diagonal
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
    obj%ipar(11) = MERGE(1, 0, GetResidual(v) .LE. 1.0E-12_DFP * NORM2(rhs))
    RETURN
  END IF

  u = obj%w(ix:ix + n - 1)
  IF (obj%ipar(1) .EQ. 1) THEN
    CALL CSRMatVec(n, u, v, a(1:nnz), ja(1:nnz), ia)
  ELSE IF (kind .EQ. 1) THEN
    v = u / diag
  ELSE
    v = -u / diag
  END IF
  obj%w(iy:iy + n - 1) = v
END SUBROUTINE DoTask

SUBROUTINE Run(obj, kind)
  TYPE(Data_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: kind

  solveLoop: DO
    CALL MINRES(n, rhs, obj%sol, obj%ipar, obj%fpar, obj%w, obj%state)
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

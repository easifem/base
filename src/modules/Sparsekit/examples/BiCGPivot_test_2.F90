!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: BiCGPivot must not report success with a wrong solution
!
! Description:
!   Regression test of issue 1253. The matrix comes from a 60 by 60 grid with
!   convection. The residual becomes large during the solve, and its rounding
!   errors stay in the recurrence. The solver must compute `b - A x` before it
!   stops with `ipar(1) = 0`. The preconditioner is ILU0.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: BiCGPivot
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRTransposeMatVec
USE Sparsekit, ONLY: ILU0
USE Sparsekit, ONLY: LUSolve
USE Sparsekit, ONLY: LUTransposeSolve
USE Sparsekit, ONLY: SolverState_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 60, n = nx * nx
CHARACTER(5), PARAMETER :: names(0:2) = ["none ", "left ", "right"]
REAL(DFP) :: a(5 * n), alu(5 * n), rhs(n), sol(n), fpar(16), w(11 * n)
REAL(DFP) :: norm
INTEGER(I4B) :: ja(5 * n), ia(n + 1), jlu(5 * n), ju(n), iw(n), ipar(16)
INTEGER(I4B) :: ii, side, ierr
LOGICAL(LGT) :: isok
TYPE(SolverState_) :: state

! Test 1: the solver converges, and the true norm is below the limit
CALL SetMatrix(0.2_DFP)
CALL SetRHS(0_I4B)
CALL SetParameters(0_I4B, 1.0E-10_DFP)
CALL Solve()
norm = TrueNorm()
CALL OK(ipar(1) .EQ. 0, "converged")
CALL OK(norm .LE. 1.01_DFP * fpar(4), "true norm")
CALL OK(ABS(norm - fpar(5)) .LE. 0.01_DFP * fpar(4), &
        "fpar(5) is the true norm")

! Test 2: a problem that is too hard for some solvers. The solver may fail,
! but ipar(1) = 0 needs a small true norm. With the preconditioner on the
! left, the rounding errors are larger than the limit.
CALL SetMatrix(5.0_DFP)
DO side = 0, 2
  isok = .TRUE.
  DO ii = 1, 4
    CALL SetRHS(ii)
    CALL SetParameters(side, 1.0E-10_DFP)
    CALL Solve()
    norm = TrueNorm()
    isok = isok .AND. ipar(1) .LE. 0 .AND. &
           (ipar(1) .LT. 0 .OR. norm .LE. 1.01_DFP * fpar(4))
  END DO
  CALL OK(isok, "hard problem, "//names(side)//": no false success")
END DO

! Test 3: the limit is too small for the rounding errors
CALL SetMatrix(0.0_DFP)
CALL SetRHS(0_I4B)
CALL SetParameters(0_I4B, 1.0E-18_DFP)
CALL Solve()
CALL OK(ipar(1) .EQ. -10, "limit too small: status")
CALL OK(TrueNorm() .LE. 1.0E-10_DFP * NORM2(rhs), &
        "limit too small: solution is still good")

CONTAINS

SUBROUTINE SetRHS(shift)
  INTEGER(I4B), INTENT(IN) :: shift
  INTEGER(I4B) :: i

  rhs = [(1.0_DFP + SIN(REAL(i + shift, DFP)), i=1, n)]
END SUBROUTINE SetRHS

! diagonal 4, lower neighbours -1 - c, and upper neighbours -1 + c
SUBROUTINE SetMatrix(c)
  REAL(DFP), INTENT(IN) :: c
  INTEGER(I4B) :: i, j, irow, nnz

  nnz = 0
  ia(1) = 1
  DO j = 1, nx
    DO i = 1, nx
      irow = (j - 1) * nx + i
      IF (j .GT. 1) CALL Add(nnz, irow - nx, -1.0_DFP - c)
      IF (i .GT. 1) CALL Add(nnz, irow - 1, -1.0_DFP - c)
      CALL Add(nnz, irow, 4.0_DFP)
      IF (i .LT. nx) CALL Add(nnz, irow + 1, -1.0_DFP + c)
      IF (j .LT. nx) CALL Add(nnz, irow + nx, -1.0_DFP + c)
      ia(irow + 1) = nnz + 1
    END DO
  END DO
  CALL ILU0(n, a, ja, ia, alu, jlu, ju, iw, ierr)
END SUBROUTINE SetMatrix

SUBROUTINE Add(nnz, icol, val)
  INTEGER(I4B), INTENT(INOUT) :: nnz
  INTEGER(I4B), INTENT(IN) :: icol
  REAL(DFP), INTENT(IN) :: val

  nnz = nnz + 1
  ja(nnz) = icol
  a(nnz) = val
END SUBROUTINE Add

SUBROUTINE SetParameters(precond, rtol)
  INTEGER(I4B), INTENT(IN) :: precond
  REAL(DFP), INTENT(IN) :: rtol

  ipar = 0
  fpar = 0.0_DFP
  ipar(2) = precond
  ipar(3) = 2  ! compare the residual with the right-hand side
  ipar(4) = SIZE(w)
  ipar(6) = 5000  ! maximum number of products
  fpar(1) = rtol
  sol = 0.0_DFP
END SUBROUTINE SetParameters

! Call the solver and do the task it asks for, until it stops
SUBROUTINE Solve()
  INTEGER(I4B) :: i, o

  tasks: DO
    CALL BiCGPivot(n, rhs, sol, ipar, fpar, w, state)
    i = ipar(8)  ! start of the input vector in w
    o = ipar(9)  ! start of the output vector in w
    SELECT CASE (ipar(1))
    CASE (1)
      CALL CSRMatVec(n, w(i:), w(o:), a, ja, ia)
    CASE (2)
      CALL CSRTransposeMatVec(n, w(i:), w(o:), a, ja, ia)
    CASE (3, 5)
      CALL LUSolve(n, w(i:), w(o:), alu, jlu, ju)
    CASE (4, 6)
      CALL LUTransposeSolve(n, w(i:), w(o:), alu, jlu, ju)
    CASE DEFAULT
      EXIT tasks
    END SELECT
  END DO tasks
END SUBROUTINE Solve

! norm of b - A x, or of M^(-1) (b - A x) with the preconditioner on the left
FUNCTION TrueNorm() RESULT(ans)
  REAL(DFP) :: ans, r(n), z(n)

  CALL CSRMatVec(n, sol, r, a, ja, ia)
  r = rhs - r
  IF (ipar(2) .EQ. 1) THEN
    CALL LUSolve(n, r, z, alu, jlu, ju)
    r = z
  END IF
  ans = NORM2(r)
END FUNCTION TrueNorm

END PROGRAM main

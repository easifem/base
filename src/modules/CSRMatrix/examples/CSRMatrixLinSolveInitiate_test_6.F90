!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: CSRMatrixLinSolveInitiate with an absolute convergence test
!
! Description:
!   Regression test of issue 983. SPARSKIT stops when
!   norm <= rtol * norm0 + atol. Before the fix, the option
!   convergenceType = TypeConvergenceOpt%absolute kept rtol, so the
!   test stayed relative. Now CSRMatrixLinSolveInitiate sets
!   fpar(1) = rtol = 0 for an absolute test, so the solver stops when
!   norm <= atol. The option convergenceIn = TypeConvergenceOpt%both
!   prints an error and tests the residual. The error message in the
!   output is expected. The matrix is tridiag(-1, 2, -1) of size 10,
!   and b = A x with a known x.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: TypeConvergenceOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_CG
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10
REAL(DFP), PARAMETER :: atol = 1.0E-6_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n), x(n), b(n)
INTEGER(I4B) :: ii

CALL TriDiag(mat, Ad)
x = [(REAL(ii, DFP), ii=1, n)]
b = MATMUL(Ad, x)

! Test 1: absolute test of the residual sets rtol to 0
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
    convergenceIn=TypeConvergenceOpt%res, &
    convergenceType=TypeConvergenceOpt%absolute, &
    rtol=1.0E-3_DFP, atol=atol)
  CALL OK(ipar(3) .EQ. 1, "absolute res: ipar(3) is 1")
  CALL OK(fpar(1) .EQ. 0.0_DFP, "absolute res: rtol is 0")
  CALL OK(fpar(2) .EQ. atol, "absolute res: atol is kept")
END BLOCK

! Test 2: CG with an absolute test stops at norm <= atol
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: sol(n)

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
    solverName=TypeSolverNameOpt%cg, &
    convergenceType=TypeConvergenceOpt%absolute, atol=atol)
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)
  CALL OK(ipar(1) .EQ. 0, "CG: converged")
  CALL OK(ABS(fpar(4) - atol) .LT. 1.0E-14_DFP, "CG: target is atol")
  CALL OK(fpar(6) .LE. atol, "CG: final norm <= atol")
END BLOCK

! Test 3: absolute test of the solution sets rtol to 0
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
    convergenceIn=TypeConvergenceOpt%sol, &
    convergenceType=TypeConvergenceOpt%absolute, atol=atol)
  CALL OK(ipar(3) .EQ. -1, "absolute sol: ipar(3) is -1")
  CALL OK(fpar(1) .EQ. 0.0_DFP, "absolute sol: rtol is 0")
END BLOCK

! Test 4: a relative test keeps rtol
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
    convergenceType=TypeConvergenceOpt%relative, &
    rtol=1.0E-3_DFP, atol=atol)
  CALL OK(ipar(3) .EQ. 2, "relative: ipar(3) is 2")
  CALL OK(fpar(1) .EQ. 1.0E-3_DFP, "relative: rtol is kept")
END BLOCK

! Test 5: convergenceIn = both gives an error and tests the residual
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
    convergenceIn=TypeConvergenceOpt%both, &
    convergenceType=TypeConvergenceOpt%relative)
  CALL OK(ipar(3) .EQ. 2, "both: ipar(3) is 2 (residual)")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! tridiag(-1, 2, -1) as CSRMatrix_ and as a dense matrix
SUBROUTINE TriDiag(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(OUT) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), i, j, nnz

  dense = 0.0_DFP
  DO i = 1, SIZE(dense, 1)
    dense(i, i) = 2.0_DFP
    IF (i .GT. 1) dense(i, i - 1) = -1.0_DFP
    IF (i .LT. SIZE(dense, 1)) dense(i, i + 1) = -1.0_DFP
  END DO

  nnz = 0
  IA(1) = 1
  DO i = 1, SIZE(dense, 1)
    DO j = 1, SIZE(dense, 2)
      IF (dense(i, j) .NE. 0.0_DFP) THEN
        nnz = nnz + 1
        A(nnz) = dense(i, j)
        JA(nnz) = j
      END IF
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE TriDiag

END PROGRAM main

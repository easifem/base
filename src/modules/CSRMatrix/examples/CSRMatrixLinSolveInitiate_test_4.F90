!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: CSRMatrixLinSolveInitiate with a preconditioner option
!
! Description:
!   Regression test of issue 696. Before the fix, a preconditioner
!   option set ipar(2) to 1, 2 or 3. The solvers then asked for
!   preconditioner solves that did nothing, and gave wrong results.
!   Now CSRMatrixLinSolveInitiate prints an error and sets
!   ipar(2) = 0, so CG solves the system without preconditioner.
!   If ipar(2) is set by hand, the preconditioner solve is the
!   identity, so the result is still correct.
!   The matrix is tridiag(-1, 2, -1) of size 10, and b = A x with a
!   known x. The error messages in the output are expected.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: TypePrecondOpt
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
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n), x(n), b(n)
INTEGER(I4B) :: ii

CALL TriDiag(mat, Ad)
x = [(REAL(ii, DFP), ii=1, n)]
b = MATMUL(Ad, x)

! Test 1: left preconditioner is rejected, CG gives the right x
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: sol(n)

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cg, &
                                 preconditionOption=TypePrecondOpt%left)
  CALL OK(ipar(2) .EQ. 0, "left: ipar(2) is 0")
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)
  CALL OK(ipar(1) .EQ. 0, "left: CG converged")
  CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "left: CG finds x")
END BLOCK

! Test 2: right and both are rejected too
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 preconditionOption=TypePrecondOpt%right)
  CALL OK(ipar(2) .EQ. 0, "right: ipar(2) is 0")
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 preconditionOption=TypePrecondOpt%both)
  CALL OK(ipar(2) .EQ. 0, "both: ipar(2) is 0")
END BLOCK

! Test 3: ipar(2) set by hand, identity preconditioner solve
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: sol(n)

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cg)
  ipar(2) = 1
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)
  CALL OK(ipar(1) .EQ. 0, "ipar(2) = 1: CG converged")
  CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "ipar(2) = 1: CG finds x")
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

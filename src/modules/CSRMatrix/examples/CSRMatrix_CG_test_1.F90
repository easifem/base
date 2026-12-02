!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: CSRMatrix_CG solves a symmetric positive definite system
!
! Description:
!   The tridiagonal matrix with 2 on the diagonal and -1 off the
!   diagonal is symmetric positive definite. The right-hand side is
!   b = A x with a known x. The parameters are set with
!   CSRMatrixLinSolveInitiate and the system is solved with
!   CSRMatrix_CG, starting from zero. The return code ipar(1) and the
!   residual |A x - b| are checked.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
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
REAL(DFP) :: Ad(n, n)
INTEGER(I4B) :: ii

Ad = 0.0_DFP
DO ii = 1, n
  Ad(ii, ii) = 2.0_DFP
  IF (ii .GT. 1) Ad(ii, ii - 1) = -1.0_DFP
  IF (ii .LT. n) Ad(ii, ii + 1) = -1.0_DFP
END DO
CALL InitiateCSR(mat, Ad)

! Test 1: default options
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: x(n), b(n), sol(n)

  x = [(REAL(ii, DFP), ii=1, n)]
  b = MATMUL(Ad, x)
  sol = 0.0_DFP

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cg)
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)

  CALL OK(ipar(1) .EQ. 0, "CG: converged")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, sol) - b)) .LT. tol, "CG: A x = b")
  CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "CG: x is found")
END BLOCK

! Test 2: tolerance and maximum number of matrix-vector products
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: b(n), sol(n)

  b = 1.0_DFP
  sol = 0.0_DFP

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%cg, &
                                 maxIter=100, rtol=1.0E-12_DFP, &
                                 atol=1.0E-14_DFP)
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)

  CALL OK(ipar(1) .EQ. 0, "CG, rtol: converged")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, sol) - b)) .LT. tol, "CG, rtol: A x = b")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! CSR matrix with the nonzero entries of a dense matrix
SUBROUTINE InitiateCSR(obj, dense)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), i, j, nnz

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
END SUBROUTINE InitiateCSR

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: CSRMatrix_DQGMRES solves a nonsymmetric system
!
! Description:
!   The matrix is tridiagonal and nonsymmetric. The right-hand side is A x
!   with a known x. CSRMatrix_DQGMRES solves the system from zero, without a
!   preconditioner and with ILUT from the right and from the left. The
!   solution must agree with x. A limit of two products must give an error
!   code.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_DQGMRES
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 50
REAL(DFP), PARAMETER :: tol = 1.0E-7_DFP
TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: x(n), b(n), sol(n)
INTEGER(I4B) :: ii, nmat

CALL Tridiagonal(mat)
x = [(REAL(ii, DFP), ii=1, n)]
CALL MatVec(obj=mat, x=x, y=b)

! Test 1: without preconditioner
CALL Start(TypePrecondOpt%none, 1000_I4B)
CALL CSRMatrix_DQGMRES(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W)
CALL OK(ipar(1) .EQ. 0, "converged")
CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "x is found")
nmat = ipar(7)

! Test 2: ILUT, which is the exact LU of a tridiagonal matrix here
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilut, &
                     lfil=2_I4B, droptol=0.0_DFP)
CALL Start(TypePrecondOpt%right, 1000_I4B)
CALL CSRMatrix_DQGMRES(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W, &
  precond=precond, verbosity=0_I4B)
CALL OK(ipar(1) .EQ. 0, "right: converged")
CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "right: x is found")
CALL OK(ipar(7) .LT. nmat, "right: fewer products")

CALL Start(TypePrecondOpt%left, 1000_I4B)
CALL CSRMatrix_DQGMRES(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W, &
  precond=precond, verbosity=0_I4B)
CALL OK(ipar(1) .EQ. 0, "left: converged")
CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "left: x is found")
CALL OK(ipar(7) .LT. nmat, "left: fewer products")

! Test 3: too few products
CALL Start(TypePrecondOpt%none, 2_I4B)
CALL CSRMatrix_DQGMRES(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, W=W, &
  verbosity=0_I4B)
CALL OK(ipar(1) .EQ. -1, "the limit of products gives -1")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! parameters of the solver, and zero as the initial guess
SUBROUTINE Start(side, maxIter)
  INTEGER(I4B), INTENT(IN) :: side
  INTEGER(I4B), INTENT(IN) :: maxIter

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, preconditionOption=side, &
    solverName=TypeSolverNameOpt%dqgmres, maxIter=maxIter, &
    rtol=1.0E-11_DFP, &
    KrylovSubspaceSize=10_I4B)
END SUBROUTINE Start

! tridiagonal matrix with the rows -1.5, 4, -0.5
SUBROUTINE Tridiagonal(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP) :: A(3 * n)
  INTEGER(I4B) :: IA(n + 1), JA(3 * n), i, j, nnz

  nnz = 0
  IA(1) = 1
  DO i = 1, n
    DO j = MAX(1, i - 1), MIN(n, i + 1)
      nnz = nnz + 1
      JA(nnz) = j
      A(nnz) = MERGE(4.0_DFP, -1.0_DFP + 0.5_DFP * (j - i), i .EQ. j)
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE Tridiagonal

END PROGRAM main

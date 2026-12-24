!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a system with LIS, with CG and the Jacobi preconditioner
!
! See Lis_tutorial_1.md for the details.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE lis, ONLY: LIS_COMM_WORLD
USE lis, ONLY: lis_finalize
USE lis, ONLY: lis_initialize
USE lis, ONLY: LIS_INT
USE lis, ONLY: LIS_MATRIX
USE lis, ONLY: lis_matrix_assemble
USE lis, ONLY: lis_matrix_create
USE lis, ONLY: lis_matrix_destroy
USE lis, ONLY: lis_matrix_import_csr
USE lis, ONLY: lis_matrix_set_size
USE lis, ONLY: LIS_REAL
USE lis, ONLY: LIS_SCALAR
USE lis, ONLY: lis_solve
USE lis, ONLY: LIS_SOLVER
USE lis, ONLY: lis_solver_create
USE lis, ONLY: lis_solver_destroy
USE lis, ONLY: lis_solver_get_iter
USE lis, ONLY: lis_solver_get_residualnorm
USE lis, ONLY: lis_solver_get_status
USE lis, ONLY: lis_solver_set_option
USE lis, ONLY: LIS_SUCCESS
USE lis, ONLY: LIS_VECTOR
USE lis, ONLY: lis_vector_destroy
USE lis, ONLY: lis_vector_duplicate
USE lis, ONLY: lis_vector_export_real64
USE lis, ONLY: lis_vector_import_real64
USE lis, ONLY: LIS_VECTOR_REAL64_REJECT_LOSS
USE lis, ONLY: lis_vector_set_all
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 50
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(CSRMatrix_) :: mat
TYPE(LIS_MATRIX) :: amat
TYPE(LIS_VECTOR) :: b, x
TYPE(LIS_SOLVER) :: solver
REAL(DFP) :: exact(n), rhs(n), sol(n), res(n)
REAL(LIS_REAL) :: normRes
INTEGER(LIS_INT) :: iter, status
INTEGER(I4B) :: ii

CALL Check(lis_initialize())

CALL Display("## Step 1: make the matrix and the right-hand side")

CALL InitiateTridiagonal(mat, n)
exact = [(REAL(ii, DFP), ii=1, n)]
CALL MatVec(obj=mat, x=exact, y=rhs)

CALL Display("## Step 2: copy them to LIS")

! The import copies the arrays, and accepts indices that start from 1
CALL Check(lis_matrix_create(LIS_COMM_WORLD, amat))
CALL Check(lis_matrix_set_size(amat, 0_LIS_INT, INT(n, LIS_INT)))
CALL Check(lis_matrix_import_csr(mat%csr%ia, mat%csr%ja, mat%A, amat))
CALL Check(lis_matrix_assemble(amat))

CALL Check(lis_vector_duplicate(amat, b))
CALL Check(lis_vector_duplicate(amat, x))
CALL Check(lis_vector_set_all(0.0_LIS_SCALAR, x))
CALL Check(lis_vector_import_real64(b, rhs, INT(n, LIS_INT), 1_LIS_INT))

CALL Display("## Step 3: solve")

CALL Check(lis_solver_create(solver))
CALL Check(lis_solver_set_option( &
           "-i cg -p jacobi -maxiter 200 -tol 1.0e-12", solver))
CALL Check(lis_solve(amat, b, x, solver))

! lis_solve returns 0 also when the solver did not converge
CALL Check(lis_solver_get_status(solver, status))
CALL Check(lis_solver_get_iter(solver, iter))
CALL Check(lis_solver_get_residualnorm(solver, normRes))
CALL Display(status, "status = ")
CALL Display(iter, "iterations = ")
CALL Display(normRes, "relative residual = ")

CALL Display("## Step 4: copy the solution back and check it")

CALL Check(lis_vector_export_real64(x, sol, INT(n, LIS_INT), 1_LIS_INT, &
                                    LIS_VECTOR_REAL64_REJECT_LOSS))
CALL MatVec(obj=mat, x=sol, y=res)
CALL OK(status .EQ. LIS_SUCCESS, "converged")
CALL OK(NORM2(res - rhs) .LT. tol * NORM2(rhs), "A x = b")
CALL OK(MAXVAL(ABS(sol - exact)) .LT. tol * n, "x is found")

CALL Check(lis_solver_destroy(solver))
CALL Check(lis_vector_destroy(x))
CALL Check(lis_vector_destroy(b))
CALL Check(lis_matrix_destroy(amat))
CALL Check(lis_finalize())
CALL DEALLOCATE (mat)

CONTAINS

! Matrix with 2 on the diagonal and -1 next to it
SUBROUTINE InitiateTridiagonal(obj, n)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: n

  REAL(DFP) :: a(3 * n)
  INTEGER(I4B) :: ia(n + 1), ja(3 * n), i, j, nnz

  nnz = 0
  ia(1) = 1
  DO i = 1, n
    DO j = MAX(1, i - 1), MIN(n, i + 1)
      nnz = nnz + 1
      a(nnz) = MERGE(2.0_DFP, -1.0_DFP, i .EQ. j)
      ja(nnz) = j
    END DO
    ia(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=a(1:nnz), IA=ia, JA=ja(1:nnz))
END SUBROUTINE InitiateTridiagonal

! Every LIS function returns an error code. It is 0 on success.
SUBROUTINE Check(ierr)
  INTEGER(LIS_INT), INTENT(IN) :: ierr
  IF (ierr .NE. LIS_SUCCESS) ERROR STOP "a LIS function failed"
END SUBROUTINE Check

END PROGRAM main

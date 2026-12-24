!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve for several right-hand sides together with block CG of LIS
!
! See Lis_tutorial_5.md for the details.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE lis, ONLY: LIS_COMM_WORLD
USE lis, ONLY: lis_finalize
USE lis, ONLY: lis_initialize
USE lis, ONLY: LIS_INT
USE lis, ONLY: LIS_MATRIX
USE lis, ONLY: lis_matrix_assemble
USE lis, ONLY: lis_matrix_create
USE lis, ONLY: lis_matrix_destroy
USE lis, ONLY: lis_matrix_get_diagonal
USE lis, ONLY: lis_matrix_import_csr
USE lis, ONLY: lis_matrix_set_size
USE lis, ONLY: LIS_REAL
USE lis, ONLY: LIS_SCALAR
USE lis, ONLY: lis_solve
USE lis, ONLY: lis_solve_block_pcg_diag
USE lis, ONLY: LIS_SOLVER
USE lis, ONLY: lis_solver_create
USE lis, ONLY: lis_solver_destroy
USE lis, ONLY: lis_solver_get_iter
USE lis, ONLY: lis_solver_get_status
USE lis, ONLY: lis_solver_set_option
USE lis, ONLY: LIS_SUCCESS
USE lis, ONLY: LIS_VECTOR
USE lis, ONLY: lis_vector_destroy
USE lis, ONLY: lis_vector_duplicate
USE lis, ONLY: lis_vector_export_real64
USE lis, ONLY: lis_vector_import_real64
USE lis, ONLY: LIS_VECTOR_REAL64_REJECT_LOSS
USE lis, ONLY: lis_vector_reciprocal
USE lis, ONLY: lis_vector_set_all
USE Test_Method, ONLY: OK
IMPLICIT NONE

! nodes on each side of the grid, unknowns, and right-hand sides
INTEGER(I4B), PARAMETER :: m = 40, n = m * m, nrhs = 4
INTEGER(LIS_INT), PARAMETER :: maxIter = 1000
REAL(LIS_REAL), PARAMETER :: rtol = 1.0E-10_LIS_REAL
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(CSRMatrix_) :: mat
TYPE(LIS_MATRIX) :: amat
TYPE(LIS_VECTOR) :: b(nrhs), x(nrhs), invdiag
TYPE(LIS_SOLVER) :: solver
REAL(DFP) :: rhs(n, nrhs), sol(n), res(n)
REAL(LIS_REAL) :: relRes(nrhs)
INTEGER(LIS_INT) :: blockSteps, scalarSteps(nrhs), iter(nrhs), status
INTEGER(I4B) :: jj

CALL Check(lis_initialize())

CALL Display("## Step 1: make the matrix and four point loads")

CALL InitiateLaplace(mat, m, 0.0_DFP)
rhs = 0.0_DFP
rhs(10 + 9 * m, 1) = 1.0_DFP
rhs(30 + 9 * m, 2) = 1.0_DFP
rhs(10 + 29 * m, 3) = 1.0_DFP
rhs(25 + 24 * m, 4) = 1.0_DFP

CALL Display("## Step 2: copy them to LIS")

CALL Check(lis_matrix_create(LIS_COMM_WORLD, amat))
CALL Check(lis_matrix_set_size(amat, 0_LIS_INT, INT(n, LIS_INT)))
CALL Check(lis_matrix_import_csr(mat%csr%ia, mat%csr%ja, mat%A, amat))
CALL Check(lis_matrix_assemble(amat))
DO jj = 1, nrhs
  CALL Check(lis_vector_duplicate(amat, b(jj)))
  CALL Check(lis_vector_duplicate(amat, x(jj)))
  CALL Check(lis_vector_import_real64(b(jj), rhs(:, jj), &
                                      INT(n, LIS_INT), 1_LIS_INT))
END DO

CALL Display("## Step 3: solve one by one with CG")

CALL Check(lis_solver_create(solver))
CALL Check(lis_solver_set_option( &
           "-i cg -p jacobi -maxiter 1000 -tol 1.0e-10", solver))
DO jj = 1, nrhs
  CALL Check(lis_vector_set_all(0.0_LIS_SCALAR, x(jj)))
  CALL Check(lis_solve(amat, b(jj), x(jj), solver))
  CALL Check(lis_solver_get_status(solver, status))
  CALL Check(lis_solver_get_iter(solver, iter(jj)))
  CALL OK(status .EQ. LIS_SUCCESS, "CG: converged")
END DO
CALL Check(lis_solver_destroy(solver))
CALL Display(iter, "iterations", orient="row")

CALL Display("## Step 4: solve all together with block CG")

! The preconditioner is the inverse of the diagonal
CALL Check(lis_vector_duplicate(amat, invdiag))
CALL Check(lis_matrix_get_diagonal(amat, invdiag))
CALL Check(lis_vector_reciprocal(invdiag))

DO jj = 1, nrhs
  CALL Check(lis_vector_set_all(0.0_LIS_SCALAR, x(jj)))
END DO
CALL Check(lis_solve_block_pcg_diag(amat, INT(nrhs, LIS_INT), b, x, &
                                    invdiag, maxIter, rtol, blockSteps, &
                                    scalarSteps, relRes))
CALL Display(blockSteps, "block iterations = ")
CALL Display(scalarSteps, "extra iterations", orient="row")
CALL Display(relRes, "relative residuals", orient="row")

DO jj = 1, nrhs
  CALL Check(lis_vector_export_real64(x(jj), sol, INT(n, LIS_INT), &
                                      1_LIS_INT, &
                                      LIS_VECTOR_REAL64_REJECT_LOSS))
  CALL MatVec(obj=mat, x=sol, y=res)
  CALL OK(NORM2(res - rhs(:, jj)) .LT. tol, "block CG: A x = b")
END DO
CALL OK(blockSteps + MAXVAL(scalarSteps) .LT. MAXVAL(iter), &
        "block CG needs fewer iterations")

DO jj = 1, nrhs
  CALL Check(lis_vector_destroy(x(jj)))
  CALL Check(lis_vector_destroy(b(jj)))
END DO
CALL Check(lis_vector_destroy(invdiag))
CALL Check(lis_matrix_destroy(amat))
CALL Check(lis_finalize())
CALL DEALLOCATE(mat)

CONTAINS

! Five-point Laplace matrix on an m x m grid, plus shift on the diagonal
SUBROUTINE InitiateLaplace(obj, m, shift)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: m
  REAL(DFP), INTENT(IN) :: shift

  REAL(DFP) :: a(5 * m * m)
  INTEGER(I4B) :: ia(m * m + 1), ja(5 * m * m), col(5), i, j, k, row, nnz
  LOGICAL(LGT) :: isok(5)

  nnz = 0
  ia(1) = 1
  DO j = 1, m
    DO i = 1, m
      row = i + (j - 1) * m
      col = [row - m, row - 1, row, row + 1, row + m]
      isok = [j .GT. 1, i .GT. 1, .TRUE., i .LT. m, j .LT. m]
      DO k = 1, 5
        IF (.NOT. isok(k)) CYCLE
        nnz = nnz + 1
        ja(nnz) = col(k)
        a(nnz) = MERGE(4.0_DFP + shift, -1.0_DFP, k .EQ. 3)
      END DO
      ia(row + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=a(1:nnz), IA=ia, JA=ja(1:nnz))
END SUBROUTINE InitiateLaplace

! Every LIS function returns an error code. It is 0 on success.
SUBROUTINE Check(ierr)
  INTEGER(LIS_INT), INTENT(IN) :: ierr
  IF (ierr .NE. LIS_SUCCESS) ERROR STOP "a LIS function failed"
END SUBROUTINE Check

END PROGRAM main

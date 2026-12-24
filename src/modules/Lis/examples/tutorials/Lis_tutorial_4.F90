!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a system with constraints with the KKT preconditioner of LIS
!
! See Lis_tutorial_4.md for the details.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetSparsity
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: ToString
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
USE lis, ONLY: LIS_SCALAR
USE lis, ONLY: lis_solve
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
USE lis, ONLY: lis_vector_set_all
USE Test_Method, ONLY: OK
IMPLICIT NONE

! nodes on each side of the grid, nodal values, and constraints
INTEGER(I4B), PARAMETER :: m = 20, np = m * m, nc = 4, n = np + nc
REAL(DFP), PARAMETER :: mean(nc) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(CSRMatrix_) :: mat
TYPE(LIS_MATRIX) :: amat
TYPE(LIS_VECTOR) :: b, x
REAL(DFP) :: rhs(n)
INTEGER(LIS_INT) :: iterDiag, iterDense

CALL Check(lis_initialize())

CALL Display("## Step 1: make the matrix [K, G^T; G, 0]")

CALL InitiateSaddlePoint(mat)
rhs(1:np) = 0.0_DFP
rhs(np + 1:n) = mean

CALL Display("## Step 2: copy it to LIS")

CALL Check(lis_matrix_create(LIS_COMM_WORLD, amat))
CALL Check(lis_matrix_set_size(amat, 0_LIS_INT, INT(n, LIS_INT)))
CALL Check(lis_matrix_import_csr(mat%csr%ia, mat%csr%ja, mat%A, amat))
CALL Check(lis_matrix_assemble(amat))
CALL Check(lis_vector_duplicate(amat, x))
CALL Check(lis_vector_duplicate(amat, b))
CALL Check(lis_vector_import_real64(b, rhs, INT(n, LIS_INT), 1_LIS_INT))

CALL Display("## Step 3: solve with two versions of the preconditioner")

CALL Solve(1_I4B, "diagonal Schur", iterDiag)
CALL Solve(2_I4B, "dense Schur", iterDense)
CALL OK(iterDense .LE. iterDiag, "dense Schur needs no more iterations")

CALL Check(lis_vector_destroy(x))
CALL Check(lis_vector_destroy(b))
CALL Check(lis_matrix_destroy(amat))
CALL Check(lis_finalize())
CALL DEALLOCATE(mat)

CONTAINS

! Solve from zero, and check the residual and the constraints
SUBROUTINE Solve(triangular, title, iter)
  INTEGER(I4B), INTENT(IN) :: triangular
  CHARACTER(*), INTENT(IN) :: title
  INTEGER(LIS_INT), INTENT(OUT) :: iter

  TYPE(LIS_SOLVER) :: solver
  REAL(DFP) :: sol(n), res(n)
  INTEGER(LIS_INT) :: status

  CALL Check(lis_solver_create(solver))
  CALL Check(lis_solver_set_option( &
             "-i fgmres -p kkt -kkt_primal "//ToString(np)// &
             " -kkt_triangular "//ToString(triangular)// &
             " -restart 50 -maxiter 1000 -tol 1.0e-11 -scale none", solver))
  CALL Check(lis_vector_set_all(0.0_LIS_SCALAR, x))
  CALL Check(lis_solve(amat, b, x, solver))
  CALL Check(lis_solver_get_status(solver, status))
  CALL Check(lis_solver_get_iter(solver, iter))
  CALL Check(lis_vector_export_real64(x, sol, INT(n, LIS_INT), 1_LIS_INT, &
                                      LIS_VECTOR_REAL64_REJECT_LOSS))
  CALL Check(lis_solver_destroy(solver))

  CALL Display(iter, title//", iterations = ")
  CALL MatVec(obj=mat, x=sol, y=res)
  CALL Display(res(np + 1:n), "mean values", orient="row")
  CALL OK(status .EQ. LIS_SUCCESS .AND. &
          NORM2(res - rhs) .LT. tol * NORM2(rhs), title//": A x = b")
  CALL OK(ALL(ABS(res(np + 1:n) - mean) .LT. tol * 10), &
          title//": constraints")
END SUBROUTINE Solve

! Number of the quarter of the grid with the node (i, j)
PURE FUNCTION Quarter(i, j) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, j
  INTEGER(I4B) :: ans
  ans = 1 + (2 * (i - 1)) / m + 2 * ((2 * (j - 1)) / m)
END FUNCTION Quarter

! K is the five-point Laplace matrix. Row k of G gives the mean value in
! quarter k. The nodal values come first, then the multipliers.
SUBROUTINE InitiateSaddlePoint(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP), PARAMETER :: g = 4.0_DFP / np
  INTEGER(I4B) :: i, j, k, row, con, col(6), tcol

  CALL Initiate(obj=obj, nrow=n, ncol=n, matrixProp="SYM")

  DO j = 1, m
    DO i = 1, m
      row = i + (j - 1) * m
      con = np + Quarter(i, j)
      CALL GetNeighbours(i, j, col, tcol)
      CALL SetSparsity(obj=obj, row=row, col=[row, con, col(1:tcol)])
      CALL SetSparsity(obj=obj, row=con, col=[row])
    END DO
  END DO
  ! LIS needs the diagonal of the zero block too
  DO k = np + 1, n
    CALL SetSparsity(obj=obj, row=k, col=[k])
  END DO
  CALL SetSparsity(obj)

  DO j = 1, m
    DO i = 1, m
      row = i + (j - 1) * m
      con = np + Quarter(i, j)
      CALL AddValue(obj, row, row, 4.0_DFP)
      CALL GetNeighbours(i, j, col, tcol)
      DO k = 1, tcol
        CALL AddValue(obj, row, col(k), -1.0_DFP)
      END DO
      CALL AddValue(obj, row, con, g)
      CALL AddValue(obj, con, row, g)
    END DO
  END DO
END SUBROUTINE InitiateSaddlePoint

SUBROUTINE AddValue(obj, row, col, val)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: row, col
  REAL(DFP), INTENT(IN) :: val
  CALL Add(obj=obj, irow=row, icolumn=col, VALUE=val, scale=1.0_DFP)
END SUBROUTINE AddValue

! Nodes to the left, right, bottom and top of the node (i, j)
SUBROUTINE GetNeighbours(i, j, col, tcol)
  INTEGER(I4B), INTENT(IN) :: i, j
  INTEGER(I4B), INTENT(OUT) :: col(:), tcol

  INTEGER(I4B) :: row

  row = i + (j - 1) * m
  tcol = 0
  IF (i .GT. 1) THEN
    tcol = tcol + 1
    col(tcol) = row - 1
  END IF
  IF (i .LT. m) THEN
    tcol = tcol + 1
    col(tcol) = row + 1
  END IF
  IF (j .GT. 1) THEN
    tcol = tcol + 1
    col(tcol) = row - m
  END IF
  IF (j .LT. m) THEN
    tcol = tcol + 1
    col(tcol) = row + m
  END IF
END SUBROUTINE GetNeighbours

! Every LIS function returns an error code. It is 0 on success.
SUBROUTINE Check(ierr)
  INTEGER(LIS_INT), INTENT(IN) :: ierr
  IF (ierr .NE. LIS_SUCCESS) ERROR STOP "a LIS function failed"
END SUBROUTINE Check

END PROGRAM main

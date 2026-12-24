!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Reuse the preconditioner of LIS in a sequence of solves
!
! See Lis_tutorial_3.md for the details.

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
USE lis, ONLY: lis_matrix_mark_values_changed
USE lis, ONLY: lis_matrix_set_csr
USE lis, ONLY: lis_matrix_set_size
USE lis, ONLY: LIS_SCALAR
USE lis, ONLY: LIS_SEQUENCE_POLICY_MANUAL
USE lis, ONLY: lis_solve_sequence
USE lis, ONLY: LIS_SOLVER
USE lis, ONLY: lis_solver_create
USE lis, ONLY: lis_solver_destroy
USE lis, ONLY: lis_solver_get_iter
USE lis, ONLY: lis_solver_get_sequence_precon_age
USE lis, ONLY: lis_solver_get_status
USE lis, ONLY: lis_solver_set_amg_coarse_basis
USE lis, ONLY: lis_solver_set_option
USE lis, ONLY: lis_solver_set_sequence_policy
USE lis, ONLY: lis_solver_set_sequence_precon_max_age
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

! nodes on each side of the grid, unknowns, and time steps
INTEGER(I4B), PARAMETER :: m = 40, n = m * m, tStep = 6
INTEGER(LIS_INT), PARAMETER :: maxAge = 2
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
! LIS uses the arrays of mat, ia and ja, so they need TARGET
TYPE(CSRMatrix_), TARGET :: mat
INTEGER(LIS_INT), ALLOCATABLE, TARGET :: ia(:), ja(:)
TYPE(LIS_MATRIX) :: amat
TYPE(LIS_VECTOR) :: b, x, ones(1)
TYPE(LIS_SOLVER) :: solver
REAL(DFP) :: u(n), rhs(n), res(n), c, cNew
INTEGER(LIS_INT) :: iter, status, age
INTEGER(I4B) :: step, ii, kk

CALL Check(lis_initialize())

CALL Display("## Step 1: make the matrix c I + K, with c = 1 / dt")

c = 1.0_DFP
CALL InitiateLaplace(mat, m, c)

CALL Display("## Step 2: give the arrays to LIS, without a copy")

! Here the indices must start from 0
ia = mat%csr%ia - 1
ja = mat%csr%ja - 1
CALL Check(lis_matrix_create(LIS_COMM_WORLD, amat))
CALL Check(lis_matrix_set_size(amat, 0_LIS_INT, INT(n, LIS_INT)))
CALL Check(lis_matrix_set_csr(ia(n + 1), ia, ja, mat%A, amat))
CALL Check(lis_matrix_assemble(amat))
CALL Check(lis_vector_duplicate(amat, b))
CALL Check(lis_vector_duplicate(amat, x))

CALL Display("## Step 3: select the reuse")

CALL Check(lis_solver_create(solver))
CALL Check(lis_solver_set_option("-i fgmres -p mfamg -restart 30 "// &
                                 "-maxiter 200 -tol 1.0e-10 -scale none", &
                                 solver))
! AMG needs at least one basis vector. For this problem it is constant.
CALL Check(lis_vector_duplicate(amat, ones(1)))
CALL Check(lis_vector_set_all(1.0_LIS_SCALAR, ones(1)))
CALL Check(lis_solver_set_amg_coarse_basis(solver, 1_LIS_INT, ones))

! Use a preconditioner again until its age is maxAge
CALL Check(lis_solver_set_sequence_policy(solver, &
                                          LIS_SEQUENCE_POLICY_MANUAL))
CALL Check(lis_solver_set_sequence_precon_max_age(solver, maxAge))

CALL Display("## Step 4: time steps")

u = 0.0_DFP
DO step = 1, tStep

  ! The time step grows, so the diagonal changes. Tell LIS about it.
  IF (step .GT. 1) THEN
    cNew = c / 1.1_DFP
    DO ii = 1, n
      DO kk = mat%csr%ia(ii), mat%csr%ia(ii + 1) - 1
        IF (mat%csr%ja(kk) .EQ. ii) mat%A(kk) = mat%A(kk) + cNew - c
      END DO
    END DO
    c = cNew
    CALL Check(lis_matrix_mark_values_changed(amat))
  END IF

  rhs = c * u + 1.0_DFP
  CALL Check(lis_vector_import_real64(b, rhs, INT(n, LIS_INT), 1_LIS_INT))
  CALL Check(lis_vector_set_all(0.0_LIS_SCALAR, x))
  CALL Check(lis_solve_sequence(amat, b, x, solver))
  CALL Check(lis_solver_get_status(solver, status))
  CALL Check(lis_solver_get_iter(solver, iter))
  CALL Check(lis_solver_get_sequence_precon_age(solver, age))
  CALL Check(lis_vector_export_real64(x, u, INT(n, LIS_INT), 1_LIS_INT, &
                                      LIS_VECTOR_REAL64_REJECT_LOSS))

  CALL Display([INT(step, LIS_INT), age, iter], &
               "step, age of the preconditioner, iterations", orient="row")
  CALL MatVec(obj=mat, x=u, y=res)
  CALL OK(status .EQ. LIS_SUCCESS .AND. &
          NORM2(res - rhs) .LT. tol * NORM2(rhs), "A x = b")
  CALL OK(age .EQ. MOD(step - 1, INT(maxAge) + 1), "age")
END DO

! Destroy the matrix of LIS before its arrays
CALL Check(lis_solver_destroy(solver))
CALL Check(lis_vector_destroy(ones(1)))
CALL Check(lis_vector_destroy(x))
CALL Check(lis_vector_destroy(b))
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

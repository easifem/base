!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve an elasticity problem with LIS and algebraic multigrid
!
! See Lis_tutorial_2.md for the details.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetSparsity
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
USE lis, ONLY: lis_matrix_import_csr
USE lis, ONLY: lis_matrix_set_size
USE lis, ONLY: LIS_SCALAR
USE lis, ONLY: lis_solve
USE lis, ONLY: LIS_SOLVER
USE lis, ONLY: lis_solver_create
USE lis, ONLY: lis_solver_destroy
USE lis, ONLY: lis_solver_get_iter
USE lis, ONLY: lis_solver_get_status
USE lis, ONLY: lis_solver_set_amg_coarse_basis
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

! nodes on each side of the square, and degrees of freedom
INTEGER(I4B), PARAMETER :: m = 41, n = 2 * m * m
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
CHARACTER(*), PARAMETER :: common = &
  " -maxiter 2000 -tol 1.0e-10 -scale none"
TYPE(CSRMatrix_) :: mat
TYPE(LIS_MATRIX) :: amat
TYPE(LIS_VECTOR) :: b, x, modes(3)
REAL(DFP) :: rhs(n), rbm(n, 3)
INTEGER(LIS_INT) :: iterJacobi, iterAMG, iterRBM
INTEGER(I4B) :: jj

CALL Check(lis_initialize())

CALL Display("## Step 1: assemble the matrix and the load")

CALL InitiateElasticity(mat)
rhs = 0.0_DFP
DO jj = 1, m
  rhs(Dof(m, jj, 2)) = -1.0_DFP / (m - 1)
END DO
CALL Display(n, "degrees of freedom = ")

CALL Display("## Step 2: copy them to LIS")

CALL Check(lis_matrix_create(LIS_COMM_WORLD, amat))
CALL Check(lis_matrix_set_size(amat, 0_LIS_INT, INT(n, LIS_INT)))
CALL Check(lis_matrix_import_csr(mat%csr%ia, mat%csr%ja, mat%A, amat))
CALL Check(lis_matrix_assemble(amat))
CALL Check(lis_vector_duplicate(amat, x))
CALL Check(lis_vector_duplicate(amat, b))
CALL Check(lis_vector_import_real64(b, rhs, INT(n, LIS_INT), 1_LIS_INT))

CALL Display("## Step 3: make the rigid body modes")

CALL GetRigidBodyModes(rbm)
DO jj = 1, 3
  CALL Check(lis_vector_duplicate(amat, modes(jj)))
  CALL Check(lis_vector_import_real64(modes(jj), rbm(:, jj), &
                                      INT(n, LIS_INT), 1_LIS_INT))
END DO

CALL Display("## Step 4: solve with three preconditioners")

CALL Solve("-i cg -p jacobi", 0_LIS_INT, "Jacobi", iterJacobi)
CALL Solve("-i fgmres -restart 30 -p mfamg", 2_LIS_INT, &
           "AMG + translations", iterAMG)
CALL Solve("-i fgmres -restart 30 -p mfamg", 3_LIS_INT, &
           "AMG + rigid body modes", iterRBM)
CALL OK(iterAMG .LT. iterJacobi, "AMG needs fewer iterations than Jacobi")
CALL OK(iterRBM .LT. iterAMG, "the rotation reduces the iterations")

DO jj = 1, 3
  CALL Check(lis_vector_destroy(modes(jj)))
END DO
CALL Check(lis_vector_destroy(x))
CALL Check(lis_vector_destroy(b))
CALL Check(lis_matrix_destroy(amat))
CALL Check(lis_finalize())
CALL DEALLOCATE(mat)

CONTAINS

! Solve from zero, and check the residual with the matrix of base
SUBROUTINE Solve(options, tModes, title, iter)
  CHARACTER(*), INTENT(IN) :: options
  INTEGER(LIS_INT), INTENT(IN) :: tModes
  CHARACTER(*), INTENT(IN) :: title
  INTEGER(LIS_INT), INTENT(OUT) :: iter

  TYPE(LIS_SOLVER) :: solver
  REAL(DFP) :: sol(n), res(n)
  INTEGER(LIS_INT) :: status

  CALL Check(lis_solver_create(solver))
  CALL Check(lis_solver_set_option(options//common, solver))
  IF (tModes .GT. 0) THEN
    CALL Check(lis_solver_set_amg_coarse_basis(solver, tModes, modes))
  END IF
  CALL Check(lis_vector_set_all(0.0_LIS_SCALAR, x))
  CALL Check(lis_solve(amat, b, x, solver))
  CALL Check(lis_solver_get_status(solver, status))
  CALL Check(lis_solver_get_iter(solver, iter))
  CALL Check(lis_vector_export_real64(x, sol, INT(n, LIS_INT), 1_LIS_INT, &
                                      LIS_VECTOR_REAL64_REJECT_LOSS))
  CALL Check(lis_solver_destroy(solver))

  CALL Display(iter, title//", iterations = ")
  CALL MatVec(obj=mat, x=sol, y=res)
  CALL OK(status .EQ. LIS_SUCCESS .AND. &
          NORM2(res - rhs) .LT. tol * NORM2(rhs), title//": A x = b")
END SUBROUTINE Solve

! Number of component c at the node in column i and row j of the grid
PURE FUNCTION Dof(i, j, c) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, j, c
  INTEGER(I4B) :: ans
  ans = 2 * (i - 1 + (j - 1) * m) + c
END FUNCTION Dof

! Two translations and one rotation. They are zero at the fixed nodes.
SUBROUTINE GetRigidBodyModes(ans)
  REAL(DFP), INTENT(OUT) :: ans(:, :)

  INTEGER(I4B) :: i, j

  ans = 0.0_DFP
  DO j = 1, m
    DO i = 2, m
      ans(Dof(i, j, 1), 1) = 1.0_DFP
      ans(Dof(i, j, 2), 2) = 1.0_DFP
      ans(Dof(i, j, 1), 3) = -(REAL(j - 1, DFP) / (m - 1) - 0.5_DFP)
      ans(Dof(i, j, 2), 3) = REAL(i - 1, DFP) / (m - 1) - 0.5_DFP
    END DO
  END DO
END SUBROUTINE GetRigidBodyModes

! Stiffness matrix of the square, which is fixed at the left side
SUBROUTINE InitiateElasticity(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  REAL(DFP) :: ke(8, 8)
  INTEGER(I4B) :: i, j, p, q, c, dofs(8), col(18), tcol

  CALL Initiate(obj=obj, nrow=n, ncol=n, matrixProp="SYM")

  ! A row has the free degrees of freedom of the nodes around its node
  DO j = 1, m
    DO i = 1, m
      tcol = 0
      DO q = MAX(1, j - 1), MIN(m, j + 1)
        DO p = MAX(2, i - 1), MIN(m, i + 1)
          col(tcol + 1:tcol + 2) = [Dof(p, q, 1), Dof(p, q, 2)]
          tcol = tcol + 2
        END DO
      END DO
      DO c = 1, 2
        IF (i .EQ. 1) THEN
          CALL SetSparsity(obj=obj, row=Dof(i, j, c), col=[Dof(i, j, c)])
        ELSE
          CALL SetSparsity(obj=obj, row=Dof(i, j, c), col=col(1:tcol))
        END IF
      END DO
    END DO
  END DO
  CALL SetSparsity(obj)

  ! Fixed rows have only a 1 on the diagonal
  DO j = 1, m
    DO c = 1, 2
      CALL Add(obj=obj, irow=Dof(1, j, c), icolumn=Dof(1, j, c), &
               VALUE=1.0_DFP, scale=1.0_DFP)
    END DO
  END DO

  CALL GetElementStiffness(ke)
  DO j = 1, m - 1
    DO i = 1, m - 1
      dofs = [Dof(i, j, 1), Dof(i, j, 2), &
              Dof(i + 1, j, 1), Dof(i + 1, j, 2), &
              Dof(i + 1, j + 1, 1), Dof(i + 1, j + 1, 2), &
              Dof(i, j + 1, 1), Dof(i, j + 1, 2)]
      DO q = 1, 8
        DO p = 1, 8
          ! nodes 1 and 4 of the first column of elements are fixed
          IF (i .EQ. 1 .AND. (IsLeft(p) .OR. IsLeft(q))) CYCLE
          CALL Add(obj=obj, irow=dofs(p), icolumn=dofs(q), &
                   VALUE=ke(p, q), scale=1.0_DFP)
        END DO
      END DO
    END DO
  END DO
END SUBROUTINE InitiateElasticity

PURE FUNCTION IsLeft(p) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: p
  LOGICAL(LGT) :: ans
  ans = p .LE. 2 .OR. p .GE. 7
END FUNCTION IsLeft

! Plane strain, lambda = mu = 1, bilinear square, 2 x 2 Gauss points.
! In 2D this matrix does not depend on the size of the element.
SUBROUTINE GetElementStiffness(ke)
  REAL(DFP), INTENT(OUT) :: ke(8, 8)

  REAL(DFP), PARAMETER :: xn(2, 4) = RESHAPE( &
    [-1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
     1.0_DFP, 1.0_DFP, -1.0_DFP, 1.0_DFP], [2, 4])
  REAL(DFP), PARAMETER :: eye(2, 2) = RESHAPE( &
    [1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 2])
  REAL(DFP) :: g(2, 4), xi(2)
  INTEGER(I4B) :: ips, i, j, c, d

  ke = 0.0_DFP
  DO ips = 1, 4
    xi = xn(:, ips) / SQRT(3.0_DFP)
    g(1, :) = 0.25_DFP * xn(1, :) * (1.0_DFP + xi(2) * xn(2, :))
    g(2, :) = 0.25_DFP * xn(2, :) * (1.0_DFP + xi(1) * xn(1, :))
    DO j = 1, 4
      DO i = 1, 4
        DO d = 1, 2
          DO c = 1, 2
            ke(2 * (i - 1) + c, 2 * (j - 1) + d) = &
              ke(2 * (i - 1) + c, 2 * (j - 1) + d) &
              + g(c, i) * g(d, j) + g(d, i) * g(c, j) &
              + eye(c, d) * DOT_PRODUCT(g(:, i), g(:, j))
          END DO
        END DO
      END DO
    END DO
  END DO
END SUBROUTINE GetElementStiffness

! Every LIS function returns an error code. It is 0 on success.
SUBROUTINE Check(ierr)
  INTEGER(LIS_INT), INTENT(IN) :: ierr
  IF (ierr .NE. LIS_SUCCESS) ERROR STOP "a LIS function failed"
END SUBROUTINE Check

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: CSRMatrix_GMRES solves a non-symmetric system
!
! Description:
!   A small non-symmetric matrix is used. The right-hand side is
!   b = A x with a known x. The parameters are set with
!   CSRMatrixLinSolveInitiate (GMRES, Krylov subspace size 6) and the
!   system is solved with CSRMatrix_GMRES, starting from zero. The
!   return code ipar(1) and the residual |A x - b| are checked.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_GMRES
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
REAL(DFP), PARAMETER :: Ad(n, n) = RESHAPE(REAL([ &
                        4, 1, 0, 0, 3, 0, &
                        2, 1, 1, 0, 0, 0, &
                        0, 5, 2, 1, 0, 0, &
                        0, 0, 1, 6, 2, 0, &
                        1, 0, 0, 1, 4, 1, &
                        0, 0, 0, 0, 2, 3], DFP), [n, n])
!! non-symmetric matrix, given column by column
TYPE(CSRMatrix_) :: mat
INTEGER(I4B) :: ii

CALL InitiateCSR(mat, Ad)

! Test 1: full Krylov subspace (m = n)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: x(n), b(n), sol(n)

  x = [(REAL(ii, DFP), ii=1, n)]
  b = MATMUL(Ad, x)
  sol = 0.0_DFP

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%gmres, &
                                 KrylovSubspaceSize=n)
  CALL CSRMatrix_GMRES(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, &
                       W=W)

  CALL OK(ipar(1) .EQ. 0, "GMRES: converged")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, sol) - b)) .LT. tol, "GMRES: A x = b")
  CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "GMRES: x is found")
END BLOCK

! Test 2: restarted GMRES (m = 3)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
  REAL(DFP) :: b(n), sol(n)

  b = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP]
  sol = 0.0_DFP

  CALL CSRMatrixLinSolveInitiate(ipar=ipar, fpar=fpar, W=W, n=n, &
                                 solverName=TypeSolverNameOpt%gmres, &
                                 KrylovSubspaceSize=3, maxIter=1000)
  CALL CSRMatrix_GMRES(obj=mat, sol=sol, rhs=b, ipar=ipar, fpar=fpar, &
                       W=W)

  CALL OK(ipar(1) .EQ. 0, "GMRES(3): converged")
  CALL OK(MAXVAL(ABS(MATMUL(Ad, sol) - b)) .LT. tol, &
          "GMRES(3): A x = b")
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: CSRMatrix_MINRES solves a saddle point problem
!
! Description:
!   The matrix is (K, B^T; B, 0). K comes from a 20 by 20 grid with a jump
!   from 1 to 100 in the coefficient. Each row of B is the sum over 4 nodes.
!   The matrix is symmetric and indefinite, and the last rows have no
!   diagonal entry. The system is solved without a preconditioner, and with
!   Jacobi and SSOR with isPositive. ILU0 is not positive definite, so it
!   must give an error code.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_MINRES
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolve
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 20, nk = nx * nx, nb = nk / 4, n = nk + nb
REAL(DFP), PARAMETER :: rtol = 1.0E-9_DFP

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: rhs(n), sol(n), sol2(n), work(n), res
INTEGER(I4B) :: ii, ierr, nmat0, nmat1

rhs = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]
CALL SaddlePointMatrix(mat)

! Test 1: without preconditioner
CALL Start(TypePrecondOpt%none)
CALL CSRMatrix_MINRES(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, W=W)
CALL Residual()
CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, "none: converged")
nmat0 = ipar(7)

! Test 2: Jacobi. The usual Jacobi needs all diagonal entries
CALL SetPrecondition(obj=mat, precond=precond, ierr=ierr, &
                     name=TypePrecondOpt%jacobi)
CALL OK(ierr .EQ. nk + 1, "jacobi: no diagonal without isPositive")
CALL SetPrecondition(obj=mat, precond=precond, isPositive=.TRUE., &
                     name=TypePrecondOpt%jacobi)
CALL Start(TypePrecondOpt%right)
CALL CSRMatrix_MINRES(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, precond=precond, verbosity=0_I4B)
CALL Residual()
CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, "jacobi: converged")
CALL OK(ipar(7) .LT. nmat0, "jacobi: fewer products")
nmat1 = ipar(7)

! Test 3: the side has no effect, and CSRMatrixLinSolve gives the same
sol2 = sol
CALL Start(TypePrecondOpt%left)
CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                       W=W, solverName=TypeSolverNameOpt%minres, &
                       precond=precond, verbosity=0_I4B)
CALL OK(ALL(sol .EQ. sol2) .AND. ipar(7) .EQ. nmat1, &
        "jacobi left with CSRMatrixLinSolve: same solution")

! Test 4: SSOR
CALL SetPrecondition(obj=mat, precond=precond, isPositive=.TRUE., &
                     name=TypePrecondOpt%ssor)
CALL Start(TypePrecondOpt%right)
CALL CSRMatrix_MINRES(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, precond=precond, verbosity=0_I4B)
CALL Residual()
CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, "ssor: converged")
CALL OK(ipar(7) .LT. nmat0, "ssor: fewer products")
WRITE (*, "(A,3I6)") "products, none, jacobi, ssor: ", nmat0, nmat1, ipar(7)

! Test 5: ILUT keeps the fill-in of the last rows. It is not positive
! definite
CALL SetPrecondition(obj=mat, precond=precond, lfil=n, droptol=0.0_DFP, &
                     name=TypePrecondOpt%ilut)
CALL Start(TypePrecondOpt%right)
CALL CSRMatrix_MINRES(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, precond=precond, verbosity=0_I4B)
CALL OK(ipar(1) .EQ. -3, "ilut: M is not positive definite")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! parameters of MINRES, and zero as the initial guess
SUBROUTINE Start(side)
  INTEGER(I4B), INTENT(IN) :: side

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%minres, &
    preconditionOption=side, maxIter=5000, rtol=rtol, atol=1.0E-30_DFP)
END SUBROUTINE Start

! relative residual
SUBROUTINE Residual()
  CALL MatVec(obj=mat, x=sol, y=work)
  res = NORM2(rhs - work) / NORM2(rhs)
END SUBROUTINE Residual

! the matrix (K, B^T; B, 0)
SUBROUTINE SaddlePointMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj

  INTEGER(I4B), PARAMETER :: di(4) = [0, -1, 1, 0], dj(4) = [-1, 0, 0, 1]
  INTEGER(I4B) :: i, j, ll, irow, i2, j2, nnz, pos
  INTEGER(I4B) :: IA(n + 1), JA(6 * n)
  REAL(DFP) :: A(6 * n), k1, k2, coeff

  nnz = 0
  IA(1) = 1
  DO j = 1, nx
    DO i = 1, nx
      irow = (j - 1) * nx + i
      nnz = nnz + 1
      pos = nnz
      JA(pos) = irow
      A(pos) = 0.0_DFP
      k1 = MERGE(100.0_DFP, 1.0_DFP, i .GT. nx / 2)
      neighbours: DO ll = 1, 4
        i2 = i + di(ll)
        j2 = j + dj(ll)
        k2 = MERGE(100.0_DFP, 1.0_DFP, i2 .GT. nx / 2)
        coeff = 2.0_DFP * k1 * k2 / (k1 + k2)
        A(pos) = A(pos) + coeff
        IF (MIN(i2, j2) .LT. 1 .OR. MAX(i2, j2) .GT. nx) CYCLE neighbours
        nnz = nnz + 1
        JA(nnz) = (j2 - 1) * nx + i2
        A(nnz) = -coeff
      END DO neighbours
      ! B^T
      nnz = nnz + 1
      JA(nnz) = nk + ((j - 1) / 2) * (nx / 2) + (i - 1) / 2 + 1
      A(nnz) = 1.0_DFP
      IA(irow + 1) = nnz + 1
    END DO
  END DO

  ! B
  DO j = 1, nx, 2
    DO i = 1, nx, 2
      irow = nk + ((j - 1) / 2) * (nx / 2) + (i - 1) / 2 + 1
      pos = (j - 1) * nx + i
      JA(nnz + 1:nnz + 4) = [pos, pos + 1, pos + nx, pos + nx + 1]
      A(nnz + 1:nnz + 4) = 1.0_DFP
      nnz = nnz + 4
      IA(irow + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE SaddlePointMatrix

END PROGRAM main

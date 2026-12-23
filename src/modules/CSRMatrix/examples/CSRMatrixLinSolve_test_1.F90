!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: CSRMatrixLinSolve with all solvers, from both sides
!
! Description:
!   CSRMatrixLinSolve solves a system on a 20 by 20 grid with each solver.
!   The matrix is symmetric for CG and nonsymmetric for the others. Each runs
!   without a preconditioner and with ILU0 from the right and from the left.
!   The residual of the original system must be small, and ILU0 must reduce
!   the number of products. The result must be the same as from the routine
!   of the solver. An unknown solver gives an error and does not change sol.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_BiCG
USE CSRMatrix_Method, ONLY: CSRMatrix_BiCGPivot
USE CSRMatrix_Method, ONLY: CSRMatrix_BiCGStab
USE CSRMatrix_Method, ONLY: CSRMatrix_CG
USE CSRMatrix_Method, ONLY: CSRMatrix_CGNR
USE CSRMatrix_Method, ONLY: CSRMatrix_DQGMRES
USE CSRMatrix_Method, ONLY: CSRMatrix_FGMRES
USE CSRMatrix_Method, ONLY: CSRMatrix_FOM
USE CSRMatrix_Method, ONLY: CSRMatrix_GMRES
USE CSRMatrix_Method, ONLY: CSRMatrix_TFQMR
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

INTEGER(I4B), PARAMETER :: nx = 20, n = nx * nx
REAL(DFP), PARAMETER :: rtol = 1.0E-9_DFP

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: rhs(n), sol(n), sol2(n), work(n), res
INTEGER(I4B) :: ii, kk, nmat0, codes(10)
CHARACTER(9), PARAMETER :: names(10) = &
  ["cg       ", "cgnr     ", "bicg     ", "dbicg    ", "bicgstab ", &
   "tfqmr    ", "fom      ", "gmres    ", "fgmres   ", "dqgmres  "]

codes = [TypeSolverNameOpt%cg, TypeSolverNameOpt%cgnr, &
         TypeSolverNameOpt%bicg, TypeSolverNameOpt%dbicg, &
         TypeSolverNameOpt%bicgstab, TypeSolverNameOpt%tfqmr, &
         TypeSolverNameOpt%fom, TypeSolverNameOpt%gmres, &
         TypeSolverNameOpt%fgmres, TypeSolverNameOpt%dqgmres]
rhs = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]

! Test 1: all solvers. The matrix is symmetric for CG only
DO kk = 1, SIZE(codes)
  CALL GridMatrix(mat, 5.0_DFP, MERGE(0.0_DFP, 0.4_DFP, kk .EQ. 1), &
                  1.0E+3_DFP)
  CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilu0)

  CALL Start(TypePrecondOpt%none)
  CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                         W=W, solverName=codes(kk), verbosity=0_I4B)
  CALL Residual()
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 100 * rtol, &
          names(kk)//" none: converged")
  nmat0 = ipar(7)

  work = sol
  CALL Start(TypePrecondOpt%none)
  sol2 = 0.0_DFP
  CALL SolveDirectly(codes(kk))
  CALL OK(ALL(work .EQ. sol2) .AND. ipar(7) .EQ. nmat0, &
          names(kk)//" none: same as the routine of the solver")

  CALL SolveWithILU(TypePrecondOpt%right, " right")
  CALL SolveWithILU(TypePrecondOpt%left, " left")
END DO

! Test 2: a solver that is not available
kk = 8
CALL Start(TypePrecondOpt%none)
sol = 2.0_DFP
CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                       W=W, solverName=TypeSolverNameOpt%superlu)
CALL OK(ipar(1) .EQ. -10 .AND. ALL(sol .EQ. 2.0_DFP), &
        "superlu: error code, sol does not change")

! Test 3: the workspace of CG is too small for GMRES
kk = 1
CALL Start(TypePrecondOpt%none)
CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                       W=W, solverName=TypeSolverNameOpt%gmres, &
                       verbosity=0_I4B)
CALL OK(ipar(1) .EQ. -2, "the workspace is too small")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! parameters of solver kk
SUBROUTINE Start(side)
  INTEGER(I4B), INTENT(IN) :: side

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=codes(kk), &
    preconditionOption=side, maxIter=5000, rtol=rtol, atol=1.0E-30_DFP, &
    KrylovSubspaceSize=20_I4B)
END SUBROUTINE Start

! relative residual of the original system
SUBROUTINE Residual()
  CALL MatVec(obj=mat, x=sol, y=work)
  res = NORM2(rhs - work) / NORM2(rhs)
END SUBROUTINE Residual

! solve with ILU0 from the given side, and check the result
SUBROUTINE SolveWithILU(side, label)
  INTEGER(I4B), INTENT(IN) :: side
  CHARACTER(*), INTENT(IN) :: label

  CALL Start(side)
  CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                         W=W, solverName=codes(kk), precond=precond, &
                         verbosity=0_I4B)
  CALL Residual()
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 100 * rtol, &
          names(kk)//label//": converged")
  CALL OK(ipar(7) .LT. nmat0, names(kk)//label//": fewer products")
END SUBROUTINE SolveWithILU

! solve with the routine of the solver
SUBROUTINE SolveDirectly(code)
  INTEGER(I4B), INTENT(IN) :: code

  SELECT CASE (code)
  CASE (TypeSolverNameOpt%cg)
    CALL CSRMatrix_CG(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%cgnr)
    CALL CSRMatrix_CGNR(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%bicg)
    CALL CSRMatrix_BiCG(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%dbicg)
    CALL CSRMatrix_BiCGPivot(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%bicgstab)
    CALL CSRMatrix_BiCGStab(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%tfqmr)
    CALL CSRMatrix_TFQMR(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%fom)
    CALL CSRMatrix_FOM(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%gmres)
    CALL CSRMatrix_GMRES(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%fgmres)
    CALL CSRMatrix_FGMRES(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE (TypeSolverNameOpt%dqgmres)
    CALL CSRMatrix_DQGMRES(obj=mat, sol=sol2, rhs=rhs, ipar=ipar, &
                        fpar=fpar, W=W, verbosity=0_I4B)
  CASE DEFAULT
    CALL OK(.FALSE., "unknown solver in the test")
  END SELECT
END SUBROUTINE SolveDirectly

! Finite volume matrix on an nx by nx grid with the coefficient k, times
! scale. k is jump in the right half of the grid and 1 in the left half.
! conv adds a convection term, which makes the matrix nonsymmetric.
SUBROUTINE GridMatrix(obj, jump, conv, scale)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: jump, conv, scale

  INTEGER(I4B), PARAMETER :: di(4) = [0, -1, 1, 0], dj(4) = [-1, 0, 0, 1]
  INTEGER(I4B) :: i, j, ll, irow, i2, j2, nnz, pos
  INTEGER(I4B) :: IA(n + 1), JA(5 * n)
  REAL(DFP) :: A(5 * n), k1, k2, coeff

  nnz = 0
  IA(1) = 1
  DO j = 1, nx
    DO i = 1, nx
      irow = (j - 1) * nx + i
      nnz = nnz + 1
      pos = nnz
      JA(pos) = irow
      A(pos) = 0.0_DFP
      k1 = MERGE(jump, 1.0_DFP, i .GT. nx / 2)
      neighbours: DO ll = 1, 4
        i2 = i + di(ll)
        j2 = j + dj(ll)
        k2 = MERGE(jump, 1.0_DFP, i2 .GT. nx / 2)
        coeff = 2.0_DFP * k1 * k2 / (k1 + k2)
        A(pos) = A(pos) + scale * coeff
        IF (MIN(i2, j2) .LT. 1 .OR. MAX(i2, j2) .GT. nx) CYCLE neighbours
        nnz = nnz + 1
        JA(nnz) = irow + di(ll) + nx * dj(ll)
        A(nnz) = scale * (-coeff + conv * (di(ll) + dj(ll)))
      END DO neighbours
      IA(irow + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE GridMatrix

END PROGRAM main

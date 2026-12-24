!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: CSRMatrixLinSolve with Jacobi and SSOR
!
! Description:
!   CSRMatrixLinSolve solves a system on a 20 by 20 grid with each solver,
!   with Jacobi and SSOR from the right and from the left. The coefficient
!   jumps from 1 to 1000. The matrix is symmetric for CG and nonsymmetric
!   for the others. The residual must be small, in the norm that the solver
!   tests. Each solver must need fewer products than without a
!   preconditioner.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: ApplyPrecondition
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolve
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 20, n = nx * nx
INTEGER(I4B), PARAMETER :: maxIter = 5000
REAL(DFP), PARAMETER :: rtol = 1.0E-9_DFP

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: rhs(n), sol(n), work(n), res
INTEGER(I4B) :: ii, kk, ip, is, nmat0, codes(11), kinds(2), sides(2)
LOGICAL(LGT) :: isok
CHARACTER(9), PARAMETER :: names(11) = &
  ["cg       ", "cgnr     ", "bicg     ", "dbicg    ", "bicgstab ", &
   "tfqmr    ", "fom      ", "gmres    ", "fgmres   ", "dqgmres  ", &
   "idrs     "]
CHARACTER(7), PARAMETER :: kindNames(2) = [" jacobi", " ssor  "]
CHARACTER(6), PARAMETER :: sideNames(2) = [" right", " left "]

codes = [TypeSolverNameOpt%cg, TypeSolverNameOpt%cgnr, &
         TypeSolverNameOpt%bicg, TypeSolverNameOpt%dbicg, &
         TypeSolverNameOpt%bicgstab, TypeSolverNameOpt%tfqmr, &
         TypeSolverNameOpt%fom, TypeSolverNameOpt%gmres, &
         TypeSolverNameOpt%fgmres, TypeSolverNameOpt%dqgmres, &
         TypeSolverNameOpt%idrs]
kinds = [TypePrecondOpt%jacobi, TypePrecondOpt%ssor]
sides = [TypePrecondOpt%right, TypePrecondOpt%left]
rhs = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]

solverLoop: DO kk = 1, SIZE(codes)
  CALL GridMatrix(mat, 1000.0_DFP, MERGE(0.0_DFP, 0.4_DFP, kk .EQ. 1), &
                  1.0_DFP)

  ! without preconditioner. A solver may fail here
  CALL Start(TypePrecondOpt%none)
  CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                         W=W, solverName=codes(kk), verbosity=0_I4B)
  nmat0 = MERGE(ipar(7), maxIter, ipar(1) .EQ. 0)

  kindLoop: DO ip = 1, SIZE(kinds)
    CALL SetPrecondition(obj=mat, precond=precond, name=kinds(ip), &
                         omega=1.2_DFP)

    sideLoop: DO is = 1, SIZE(sides)
      CALL Start(sides(is))
      CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, &
                             fpar=fpar, W=W, solverName=codes(kk), &
                             precond=precond, verbosity=0_I4B)
      CALL Residual(isLeft=is .EQ. 2 .AND. kk .NE. 1 .AND. &
                    kk .NE. 11)
      isok = ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol
      CALL OK(isok, names(kk)//kindNames(ip)//sideNames(is)//": converged")
      CALL OK(ipar(7) .LT. nmat0, &
              names(kk)//kindNames(ip)//sideNames(is)//": fewer products")
    END DO sideLoop
  END DO kindLoop
END DO solverLoop

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! parameters of solver kk, and zero as the initial guess
SUBROUTINE Start(side)
  INTEGER(I4B), INTENT(IN) :: side

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=codes(kk), &
    preconditionOption=side, maxIter=maxIter, rtol=rtol, &
    atol=1.0E-30_DFP, KrylovSubspaceSize=20_I4B)
END SUBROUTINE Start

! relative residual r = rhs - mat * sol. If isLeft is true, M^{-1} is applied
! to r and rhs first, as the solvers do for the left side. CG and IDR(s) do
! not.
SUBROUTINE Residual(isLeft)
  LOGICAL(LGT), INTENT(IN) :: isLeft

  REAL(DFP) :: r(n), z(n)

  CALL MatVec(obj=mat, x=sol, y=work)
  r = rhs - work
  res = NORM2(r) / NORM2(rhs)
  IF (.NOT. isLeft) RETURN

  CALL ApplyPrecondition(precond=precond, sol=z, rhs=r)
  res = NORM2(z)
  CALL ApplyPrecondition(precond=precond, sol=z, rhs=rhs)
  res = res / NORM2(z)
END SUBROUTINE Residual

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

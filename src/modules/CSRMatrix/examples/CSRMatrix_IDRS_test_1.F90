!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: CSRMatrix_IDRS solves a convection-diffusion problem
!
! Description:
!   The matrix comes from a 60 by 60 grid with a convection term. It is
!   nonsymmetric. The system is solved for several s, without a
!   preconditioner and with ILU0. With a strong convection, the residual
!   norm becomes very large during the solve. ipar(1) can be 0 only if the
!   true residual is small.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_IDRS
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

INTEGER(I4B), PARAMETER :: nx = 60, n = nx * nx
INTEGER(I4B), PARAMETER :: ss(4) = [1, 2, 4, 8]
REAL(DFP), PARAMETER :: rtol = 1.0E-10_DFP

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: rhs(n), sol(n), sol2(n), work(n), res
INTEGER(I4B) :: ii, nmat(4), nmat1
CHARACTER(5) :: name

rhs = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]
CALL GridMatrix(mat, 0.4_DFP)

! Test 1: without preconditioner. A larger s needs fewer products
DO ii = 1, SIZE(ss)
  WRITE (name, "(A,I1)") "s = ", ss(ii)
  CALL Start(TypePrecondOpt%none, ss(ii), 1000_I4B)
  CALL CSRMatrix_IDRS(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, verbosity=0_I4B)
  CALL Residual()
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 1.1_DFP * rtol, name//": converged")
  nmat(ii) = ipar(7)
END DO
WRITE (*, "(A,4I6)") "products, s = 1, 2, 4, 8: ", nmat
CALL OK(ALL(nmat(2:4) .LT. nmat(1:3)), "a larger s: fewer products")

! Test 2: ILU0. The side has no effect
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilu0)
CALL Start(TypePrecondOpt%right, 4_I4B, 1000_I4B)
CALL CSRMatrix_IDRS(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                    W=W, precond=precond)
CALL Residual()
CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 1.1_DFP * rtol, "ilu0: converged")
CALL OK(2 * ipar(7) .LT. nmat(3), "ilu0: fewer products")
nmat1 = ipar(7)
sol2 = sol
CALL Start(TypePrecondOpt%left, 4_I4B, 1000_I4B)
CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                       W=W, solverName=TypeSolverNameOpt%idrs, &
                       precond=precond, verbosity=0_I4B)
CALL OK(ALL(sol .EQ. sol2) .AND. ipar(7) .EQ. nmat1, &
        "ilu0 left with CSRMatrixLinSolve: same solution")

! Test 3: too few products
CALL Start(TypePrecondOpt%right, 4_I4B, 10_I4B)
CALL CSRMatrix_IDRS(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                    W=W, precond=precond, verbosity=0_I4B)
CALL OK(ipar(1) .EQ. -1, "the limit of products gives -1")

! Test 4: strong convection. ILU0 is a bad preconditioner here
CALL GridMatrix(mat, 5.0_DFP)
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilu0)
DO ii = 2, SIZE(ss)
  WRITE (name, "(A,I1)") "s = ", ss(ii)
  CALL Start(TypePrecondOpt%right, ss(ii), 5000_I4B)
  CALL CSRMatrix_IDRS(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, precond=precond, verbosity=0_I4B)
  CALL Residual()
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 1.1_DFP * rtol, &
          name//", strong convection: true residual is small")
END DO

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! parameters of IDRS, and zero as the initial guess
SUBROUTINE Start(side, s, maxIter)
  INTEGER(I4B), INTENT(IN) :: side, s, maxIter

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%idrs, &
    preconditionOption=side, maxIter=maxIter, rtol=rtol, &
    atol=1.0E-30_DFP, KrylovSubspaceSize=s)
END SUBROUTINE Start

! relative residual
SUBROUTINE Residual()
  CALL MatVec(obj=mat, x=sol, y=work)
  res = NORM2(rhs - work) / NORM2(rhs)
END SUBROUTINE Residual

! Finite volume matrix on an nx by nx grid with the coefficient 1.
! conv adds a convection term, which makes the matrix nonsymmetric.
SUBROUTINE GridMatrix(obj, conv)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: conv

  INTEGER(I4B), PARAMETER :: di(4) = [0, -1, 1, 0], dj(4) = [-1, 0, 0, 1]
  INTEGER(I4B) :: i, j, ll, irow, i2, j2, nnz, pos
  INTEGER(I4B) :: IA(n + 1), JA(5 * n)
  REAL(DFP) :: A(5 * n)

  nnz = 0
  IA(1) = 1
  DO j = 1, nx
    DO i = 1, nx
      irow = (j - 1) * nx + i
      nnz = nnz + 1
      pos = nnz
      JA(pos) = irow
      A(pos) = 4.0_DFP
      neighbours: DO ll = 1, 4
        i2 = i + di(ll)
        j2 = j + dj(ll)
        IF (MIN(i2, j2) .LT. 1 .OR. MAX(i2, j2) .GT. nx) CYCLE neighbours
        nnz = nnz + 1
        JA(nnz) = irow + di(ll) + nx * dj(ll)
        A(nnz) = -1.0_DFP + conv * (di(ll) + dj(ll))
      END DO neighbours
      IA(irow + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE GridMatrix

END PROGRAM main

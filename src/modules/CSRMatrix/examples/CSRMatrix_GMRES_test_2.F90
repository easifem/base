!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: CSRMatrix_GMRES with all preconditioners from both sides
!
! Description:
!   The matrix is nonsymmetric, and its values are about 1.0E+10. Each of
!   the seven preconditioners is used from the left and from the right. The
!   solver must need fewer products than without a preconditioner, and the
!   residual of the original system must be small. The large values check
!   the convergence test from the left, which must not stop too early.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_GMRES
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 30, n = nx * nx
REAL(DFP), PARAMETER :: rtol = 1.0E-9_DFP

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: rhs(n), sol(n), work(n), res
INTEGER(I4B) :: ii, kk, nmat, nmat0
INTEGER(I4B) :: kinds(7)
CHARACTER(5), PARAMETER :: names(7) = &
  ["ilut ", "ilutp", "ilud ", "iludp", "iluk ", "ilu0 ", "milu0"]

kinds = [TypePrecondOpt%ilut, TypePrecondOpt%ilutp, TypePrecondOpt%ilud, &
         TypePrecondOpt%iludp, TypePrecondOpt%iluk, TypePrecondOpt%ilu0, &
         TypePrecondOpt%milu0]
rhs = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]
CALL GridMatrix(mat, 5.0_DFP, 0.4_DFP, 1.0E+10_DFP)

! Test 1: without preconditioner
CALL Solve(TypePrecondOpt%none, .FALSE.)
CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, "none: converged")
nmat0 = nmat

! Test 2: all preconditioners
DO kk = 1, 7
  CALL SetPrecondition(obj=mat, precond=precond, name=kinds(kk), lfil=4)
  CALL Solve(TypePrecondOpt%right, .TRUE.)
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, &
          names(kk)//" right: converged")
  CALL OK(nmat .LT. nmat0 / 2, names(kk)//" right: fewer products")

  ! the solver tests norm(M^{-1} r), so the residual can be a bit larger
  CALL Solve(TypePrecondOpt%left, .TRUE.)
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 100 * rtol, &
          names(kk)//" left: converged")
  CALL OK(nmat .LT. nmat0 / 2, names(kk)//" left: fewer products")
  CALL OK(ipar(2) .EQ. 1 .AND. fpar(1) .EQ. rtol .AND. &
          fpar(2) .EQ. 1.0E-30_DFP, &
          names(kk)//" left: ipar(2) and fpar do not change")
END DO

! Test 3: zero right-hand side from the left
rhs = 0.0_DFP
CALL Solve(TypePrecondOpt%left, .TRUE.)
CALL OK(ipar(1) .EQ. 0 .AND. ALL(sol .EQ. 0.0_DFP), "rhs is zero")

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! solve mat * sol = rhs from zero. On return, res is the residual norm of the
! original system divided by the norm of rhs. nmat is the number of products
SUBROUTINE Solve(option, usePrecond)
  INTEGER(I4B), INTENT(IN) :: option
  LOGICAL, INTENT(IN) :: usePrecond

  sol = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%gmres, &
    preconditionOption=option, maxIter=3000, rtol=rtol, atol=1.0E-30_DFP, &
    KrylovSubspaceSize=20_I4B)
  IF (usePrecond) THEN
    CALL CSRMatrix_GMRES(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, precond=precond, verbosity=0_I4B)
  ELSE
    CALL CSRMatrix_GMRES(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, verbosity=0_I4B)
  END IF
  nmat = ipar(7)
  CALL MatVec(obj=mat, x=sol, y=work)
  res = NORM2(rhs - work) / NORM2(rhs)
END SUBROUTINE Solve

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

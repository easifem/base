!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: CSRMatrix_CG with a preconditioner
!
! Description:
!   The matrix is symmetric positive definite, and its coefficient jumps
!   from 1 to 1000. CG needs many iterations without a preconditioner. With
!   ILU0, MILU0 and ILUK it must need far fewer, and give the correct
!   solution. The CG routine of Sparsekit does not converge here with a
!   preconditioner on one side, so CSRMatrix_CG uses PCG.
!   The test also checks wrong input, and several solves in OpenMP threads.
!   Three error messages in the output are expected.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_CG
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
REAL(DFP) :: res2, sols(n, 4), sols0(n, 4)
INTEGER(I4B) :: kinds(3), status(4)
CHARACTER(5), PARAMETER :: names(3) = ["ilu0 ", "milu0", "iluk "]

kinds = [TypePrecondOpt%ilu0, TypePrecondOpt%milu0, TypePrecondOpt%iluk]
rhs = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]
CALL GridMatrix(mat, 1000.0_DFP, 0.0_DFP, 1.0_DFP)

! Test 1: without preconditioner
CALL Solve(TypePrecondOpt%none, .FALSE.)
CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, "none: converged")
nmat0 = nmat

! Test 2: symmetric preconditioners, the side has no effect
DO kk = 1, 3
  CALL SetPrecondition(obj=mat, precond=precond, name=kinds(kk), lfil=1)
  CALL Solve(TypePrecondOpt%right, .TRUE.)
  CALL OK(ipar(1) .EQ. 0 .AND. res .LT. 10 * rtol, &
          names(kk)//" right: converged")
  CALL OK(nmat .LT. nmat0 / 10, names(kk)//" right: fewer products")
  CALL OK(ipar(2) .EQ. 2 .AND. fpar(1) .EQ. rtol, &
          names(kk)//" right: ipar(2) and fpar(1) do not change")
  ii = nmat
  CALL Solve(TypePrecondOpt%left, .TRUE.)
  CALL OK(ipar(1) .EQ. 0 .AND. nmat .EQ. ii, names(kk)//" left: same")
END DO

! Test 3: precond without a side. The preconditioner is used
CALL Solve(TypePrecondOpt%none, .TRUE.)
CALL OK(ipar(1) .EQ. 0 .AND. nmat .LT. nmat0 / 10, "precond without side")

! Test 4: a negative preconditioner is a breakdown
precond%A(1:n) = -precond%A(1:n)
CALL Solve(TypePrecondOpt%right, .TRUE.)
CALL OK(ipar(1) .EQ. -3, "negative preconditioner: ipar(1) is -3")

! Test 5: a side without precond. The system is solved without it
CALL Solve(TypePrecondOpt%right, .FALSE.)
CALL OK(ipar(1) .EQ. 0 .AND. nmat .EQ. nmat0, "side without precond")

! Test 6: precond is not ready, or is for another matrix
CALL DEALLOCATE(precond)
CALL Solve(TypePrecondOpt%right, .TRUE.)
CALL OK(ipar(1) .EQ. -10 .AND. ALL(sol .EQ. 0.0_DFP), "precond not ready")
BLOCK
  TYPE(CSRMatrix_) :: small
  CALL Initiate(obj=small, A=[1.0_DFP, 1.0_DFP], IA=[1, 2, 3], JA=[1, 2])
  CALL SetPrecondition(small, precond, TypePrecondOpt%ilu0)
  CALL Solve(TypePrecondOpt%right, .TRUE.)
  CALL OK(ipar(1) .EQ. -10 .AND. ALL(sol .EQ. 0.0_DFP), &
          "precond of another matrix")
  CALL DEALLOCATE(small)
END BLOCK

! Test 7: four solves, one after the other and in threads
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilu0)
DO ii = 1, 4
  CALL SolveOne(ii, sols0(:, ii), status(ii))
END DO
CALL OK(ALL(status .EQ. 0), "four solves: converged")
sols = 0.0_DFP
!$OMP PARALLEL DO NUM_THREADS(4)
DO ii = 1, 4
  CALL SolveOne(ii, sols(:, ii), status(ii))
END DO
!$OMP END PARALLEL DO
CALL OK(ALL(status .EQ. 0), "four threads: converged")
res2 = MAXVAL(ABS(sols - sols0)) / MAXVAL(ABS(sols0))
CALL OK(res2 .LT. 1.0E-12_DFP, "four threads: same solutions")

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
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%cg, &
    preconditionOption=option, maxIter=3000, rtol=rtol, atol=1.0E-30_DFP)
  IF (usePrecond) THEN
    CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, precond=precond, verbosity=0_I4B)
  ELSE
    CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                      W=W, verbosity=0_I4B)
  END IF
  nmat = ipar(7)
  CALL MatVec(obj=mat, x=sol, y=work)
  res = NORM2(rhs - work) / NORM2(rhs)
END SUBROUTINE Solve

SUBROUTINE SolveOne(id, x, ierr)
  INTEGER(I4B), INTENT(IN) :: id
  REAL(DFP), INTENT(INOUT) :: x(:)
  INTEGER(I4B), INTENT(OUT) :: ierr

  INTEGER(I4B), ALLOCATABLE :: ip(:)
  REAL(DFP), ALLOCATABLE :: fp(:), wk(:)
  REAL(DFP) :: b(n)

  b = rhs + id
  x = 0.0_DFP
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ip, fpar=fp, W=wk, n=n, solverName=TypeSolverNameOpt%cg, &
    preconditionOption=TypePrecondOpt%right)
  CALL CSRMatrix_CG(obj=mat, sol=x, rhs=b, ipar=ip, fpar=fp, W=wk, &
                    precond=precond, verbosity=0_I4B)
  ierr = ip(1)
END SUBROUTINE SolveOne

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

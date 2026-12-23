!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: ReverseCuthillMcKee reduces the bandwidth and helps ILU0
!
! Description:
!   The matrix comes from a 30 by 30 grid with a mixed numbering, so its
!   bandwidth is large. The ordering must be a permutation, and the permuted
!   matrix must have a small bandwidth. A system is then solved with CG and
!   ILU0, with and without the ordering. The solutions must agree, and the
!   ordering must reduce the number of products. A matrix that is not square
!   must give an empty ordering.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: SparseMatrixReOrdering_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: CSRMatrix_CG
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetBandwidth
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: Permute
USE CSRMatrix_Method, ONLY: PermuteVector
USE CSRMatrix_Method, ONLY: ReverseCuthillMcKee
USE CSRMatrix_Method, ONLY: SetPrecondition
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nx = 30, n = nx * nx
REAL(DFP), PARAMETER :: tol = 1.0E-7_DFP

TYPE(CSRMatrix_) :: mat, matp, rect
TYPE(SparseMatrixReOrdering_) :: reorder
INTEGER(I4B) :: ii, ml, mu, ml0, mu0, nmat, nmat0
REAL(DFP) :: x(n), b(n), bp(n), sol(n), solp(n)

! 367 and 900 have no common divisor, so this is a permutation
CALL GridMatrix(mat, [(MOD(ii * 367, n) + 1, ii=1, n)])
CALL GetBandwidth(mat, ml0, mu0)

! Test 1: the ordering
CALL ReverseCuthillMcKee(reorder=reorder, csrMat=mat)
CALL OK(TRIM(reorder%name) .EQ. "RCM", "name")
CALL OK(SIZE(reorder%PERM) .EQ. n .AND. IsPermutation(reorder%PERM), &
        "PERM is a permutation")
CALL OK(ALL(reorder%IPERM(reorder%PERM) .EQ. [(ii, ii=1, n)]), &
        "IPERM is the inverse")

! Test 2: the bandwidth. The best value for this grid is nx
matp = Permute(obj=mat, rowPERM=reorder, colPERM=reorder)
CALL GetBandwidth(matp, ml, mu)
CALL OK(ml .LE. nx + 2 .AND. mu .LE. nx + 2, "small bandwidth")
CALL OK(ml0 .GT. 10 * ml, "large bandwidth before")

! Test 3: solve with and without the ordering
x = [(1.0_DFP + SIN(REAL(ii, DFP)), ii=1, n)]
CALL MatVec(obj=mat, x=x, y=b)
CALL Solve(mat, b, sol, nmat0)
CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "without ordering: solution")

CALL PermuteVector(reorder=reorder, x=b, y=bp)
CALL Solve(matp, bp, solp, nmat)
CALL PermuteVector(reorder=reorder, x=solp, y=sol, isInverse=.TRUE.)
CALL OK(MAXVAL(ABS(sol - x)) .LT. tol, "with ordering: solution")
CALL OK(nmat .LT. nmat0, "with ordering: fewer products")
WRITE (*, "(A,2I6)") "bandwidth before and after: ", ml0, ml
WRITE (*, "(A,2I6)") "products before and after: ", nmat0, nmat

! Test 4: a matrix that is not square
CALL Initiate(obj=rect, ncol=3, nrow=2)
CALL ReverseCuthillMcKee(reorder=reorder, csrMat=rect)
CALL OK(.NOT. ALLOCATED(reorder%PERM) .AND. &
        .NOT. ALLOCATED(reorder%IPERM), "not square: empty ordering")

CALL DEALLOCATE(mat)
CALL DEALLOCATE(matp)
CALL DEALLOCATE(rect)

CONTAINS

! solve with CG and ILU0 from zero
SUBROUTINE Solve(obj, rhs, ans, nprod)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(INOUT) :: rhs(:)
  REAL(DFP), INTENT(INOUT) :: ans(:)
  INTEGER(I4B), INTENT(OUT) :: nprod

  TYPE(CSRPrecondition_) :: precond
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  ans = 0.0_DFP
  CALL SetPrecondition(obj=obj, precond=precond, name=TypePrecondOpt%ilu0)
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%cg, &
    preconditionOption=TypePrecondOpt%right, maxIter=2000, &
    rtol=1.0E-11_DFP)
  CALL CSRMatrix_CG(obj=obj, sol=ans, rhs=rhs, ipar=ipar, fpar=fpar, &
                    W=W, precond=precond, verbosity=0_I4B)
  CALL OK(ipar(1) .EQ. 0, "CG converged")
  nprod = ipar(7)
END SUBROUTINE Solve

! True if perm contains each of 1, ..., SIZE(perm) once
FUNCTION IsPermutation(perm) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: perm(:)
  LOGICAL(LGT) :: ans

  LOGICAL(LGT) :: seen(SIZE(perm))
  INTEGER(I4B) :: jj

  ans = .FALSE.
  seen = .FALSE.
  DO jj = 1, SIZE(perm)
    IF (perm(jj) .LT. 1 .OR. perm(jj) .GT. SIZE(perm)) RETURN
    IF (seen(perm(jj))) RETURN
    seen(perm(jj)) = .TRUE.
  END DO
  ans = .TRUE.
END FUNCTION IsPermutation

! five-point matrix on an nx by nx grid. Node i of the grid has the number
! num(i). The coefficient jumps from 1 to 10.
SUBROUTINE GridMatrix(obj, num)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: num(n)

  INTEGER(I4B), PARAMETER :: di(4) = [0, -1, 1, 0], dj(4) = [-1, 0, 0, 1]
  INTEGER(I4B) :: i, j, ll, node, i2, j2, nnz, pos, irow
  INTEGER(I4B) :: IA(n + 1), JA(5 * n), old(n)
  REAL(DFP) :: A(5 * n), k1, k2, coeff

  DO i = 1, n
    old(num(i)) = i
  END DO

  nnz = 0
  IA(1) = 1
  DO irow = 1, n
    node = old(irow)
    i = MOD(node - 1, nx) + 1
    j = (node - 1) / nx + 1
    nnz = nnz + 1
    pos = nnz
    JA(pos) = irow
    A(pos) = 0.0_DFP
    k1 = MERGE(10.0_DFP, 1.0_DFP, i .GT. nx / 2)
    neighbours: DO ll = 1, 4
      i2 = i + di(ll)
      j2 = j + dj(ll)
      k2 = MERGE(10.0_DFP, 1.0_DFP, i2 .GT. nx / 2)
      coeff = 2.0_DFP * k1 * k2 / (k1 + k2)
      A(pos) = A(pos) + coeff
      IF (MIN(i2, j2) .LT. 1 .OR. MAX(i2, j2) .GT. nx) CYCLE neighbours
      nnz = nnz + 1
      JA(nnz) = num((j2 - 1) * nx + i2)
      A(nnz) = -coeff
    END DO neighbours
    IA(irow + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE GridMatrix

END PROGRAM main

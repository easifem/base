!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Reorder a matrix to improve the preconditioner
!
! The unknowns are on a grid with 30 x 30 points, but their numbers are
! mixed. A mesh generator can give such numbers. Then connected points have
! very different numbers, the bandwidth is large, and ILU0 is less accurate.
!
! The reverse Cuthill-McKee (RCM) ordering gives similar numbers to connected
! points. Read tutorial 5 first.
!
! It only shows the output of the routines. It is not a test.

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
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetPrecondition
USE CSRMatrix_Method, ONLY: SetSparsity
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: m = 30  ! number of points in x and in y
INTEGER(I4B), PARAMETER :: n = m * m  ! number of unknowns

TYPE(CSRMatrix_) :: mat, matNew
TYPE(SparseMatrixReOrdering_) :: reorder
REAL(DFP) :: exact(n), rhs(n), sol(n), rhsNew(n), solNew(n)
INTEGER(I4B) :: ii, ml, mu

CALL SetMatrix(mat)

! Choose the solution first, to check the result
exact = [(REAL(ii, DFP) / n, ii=1, n)]
CALL MatVec(obj=mat, x=exact, y=rhs)

CALL Display("## Step 1: solve without a new ordering")

! ml and mu are the bandwidths below and above the diagonal
CALL GetBandwidth(mat, ml, mu)
CALL Display(val=ml, msg="bandwidth = ")
CALL Solve(mat, rhs, sol)

CALL Display("## Step 2: compute the ordering")

! PERM(i) is the old number of the new row i
CALL ReverseCuthillMcKee(reorder=reorder, csrMat=mat)
CALL Display(val=reorder%PERM(1:5), msg="old numbers of the first rows", &
             orient="row")

CALL Display("## Step 3: reorder the matrix and the right-hand side")

! Use the same ordering for rows and columns. The matrix stays symmetric.
matNew = Permute(obj=mat, rowPERM=reorder, colPERM=reorder)
CALL PermuteVector(reorder=reorder, x=rhs, y=rhsNew)
CALL GetBandwidth(matNew, ml, mu)
CALL Display(val=ml, msg="bandwidth = ")

CALL Display("## Step 4: solve the new system")

CALL Solve(matNew, rhsNew, solNew)

! The solution has the new numbers. Go back to the old ones.
CALL PermuteVector(reorder=reorder, x=solNew, y=sol, isInverse=.TRUE.)
CALL Display(val=MAXVAL(ABS(sol - exact)) .LT. 1.0E-7_DFP, &
             msg="error is below 1.0E-7 = ")

CALL DEALLOCATE(mat)
CALL DEALLOCATE(matNew)

CONTAINS

! Solve with CG and ILU0 from zero
SUBROUTINE Solve(obj, b, x)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(INOUT) :: b(:), x(:)
  TYPE(CSRPrecondition_) :: precond
  INTEGER(I4B), ALLOCATABLE :: ipar(:)
  REAL(DFP), ALLOCATABLE :: fpar(:), W(:)

  CALL SetPrecondition(obj=obj, precond=precond, name=TypePrecondOpt%ilu0)
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%cg, &
    maxIter=1000_I4B, rtol=1.0E-10_DFP, atol=1.0E-30_DFP)
  x = 0.0_DFP
  CALL CSRMatrix_CG(obj=obj, sol=x, rhs=b, ipar=ipar, fpar=fpar, W=W, &
                    precond=precond, verbosity=0_I4B)
  CALL Display(val=ipar(1), msg="status, 0 is success = ")
  CALL Display(val=ipar(7), msg="number of products = ")
END SUBROUTINE Solve

! Each point is connected to its neighbours on the left, right, below and
! above
SUBROUTINE SetMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), PARAMETER :: dx(4) = [-1, 1, 0, 0], dy(4) = [0, 0, -1, 1]
  INTEGER(I4B) :: ix, iy, jx, jy, i, k, step

  CALL Initiate(obj=obj, nrow=n, ncol=n)

  ! The first step sets the pattern, and the second one sets the values
  DO step = 1, 2
    DO iy = 1, m
      DO ix = 1, m
        i = Number(ix, iy)
        IF (step .EQ. 1) THEN
          CALL SetSparsity(obj=obj, row=i, col=[i])
        ELSE
          CALL Set(obj=obj, irow=i, icolumn=i, VALUE=4.0_DFP)
        END IF
        neighbours: DO k = 1, 4
          jx = ix + dx(k)
          jy = iy + dy(k)
          IF (MIN(jx, jy) .LT. 1 .OR. MAX(jx, jy) .GT. m) CYCLE neighbours
          IF (step .EQ. 1) THEN
            CALL SetSparsity(obj=obj, row=i, col=[Number(jx, jy)])
          ELSE
            CALL Set(obj=obj, irow=i, icolumn=Number(jx, jy), &
                     VALUE=-1.0_DFP)
          END IF
        END DO neighbours
      END DO
    END DO
    IF (step .EQ. 1) CALL SetSparsity(obj)
  END DO
END SUBROUTINE SetMatrix

! The mixed number of a point. 367 and n have no common divisor, so each
! number appears once.
FUNCTION Number(ix, iy) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ix, iy
  INTEGER(I4B) :: ans
  ans = MOD(((iy - 1) * m + ix) * 367, n) + 1
END FUNCTION Number

END PROGRAM main

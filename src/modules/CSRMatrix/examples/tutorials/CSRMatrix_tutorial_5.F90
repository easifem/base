!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a symmetric system with CG and a preconditioner
!
! The unknowns are on a grid with 40 x 40 points. The matrix comes from
! diffusion, so it is symmetric positive definite. The coefficient is 1 in
! the left half of the grid and 100 in the right half. This makes the system
! hard to solve.
!
! An iterative solver needs less memory than the direct solver of tutorial
! 3. A preconditioner reduces the number of iterations.
!
! It only shows the output of the routines. It is not a test.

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
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetPrecondition
USE CSRMatrix_Method, ONLY: SetSparsity
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: m = 40  ! number of points in x and in y
INTEGER(I4B), PARAMETER :: n = m * m  ! number of unknowns

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: exact(n), rhs(n), sol(n)

CALL SetMatrix(mat)

! Choose the solution first, to check the solver: all unknowns are 1
exact = 1.0_DFP
CALL MatVec(obj=mat, x=exact, y=rhs)

CALL Display("## Step 1: CG without a preconditioner")

! This routine sets the options of the solver, and allocates ipar, fpar and
! W. The solver stops if norm(rhs - A sol) <= rtol * norm(rhs) + atol.
CALL CSRMatrixLinSolveInitiate( &
  ipar=ipar, fpar=fpar, W=W, n=n, solverName=TypeSolverNameOpt%cg, &
  maxIter=1000_I4B, rtol=1.0E-10_DFP, atol=1.0E-30_DFP)

! sol is the initial guess on input, and the solution on output
sol = 0.0_DFP

! The routine prints a report. verbosity=0 prints nothing.
CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, W=W)

! Always check ipar(1). It is negative if the solver failed.
CALL Display(val=ipar(1), msg="status, 0 is success = ")
CALL Display(val=ipar(7), msg="number of products = ")
CALL Display(val=MAXVAL(ABS(sol - exact)) .LT. 1.0E-6_DFP, &
             msg="error is below 1.0E-6 = ")

CALL Display("## Step 2: CG with Jacobi")

! Jacobi uses only the diagonal. It is the cheapest preconditioner.
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%jacobi)
CALL Solve()

CALL Display("## Step 3: CG with SSOR")

! omega is between 0 and 2. Try some values for your problem.
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ssor, &
                     omega=1.6_DFP)
CALL Solve()

CALL Display("## Step 4: CG with ILU0")

! ILU0 computes approximate factors with the pattern of the matrix
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilu0)
CALL Solve()

CALL Display("## Step 5: CG with ILUK")

! lfil is the level of fill. A larger value gives better factors, but they
! need more memory and time.
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%iluk, &
                     lfil=2_I4B)
CALL Solve()

! Do not use ILUT, ILUTP, ILUD and ILUDP with CG. Their factors are not
! symmetric.

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! Solve the system from zero with the current preconditioner. The options in
! ipar and fpar are still valid, so there is no need to set them again.
SUBROUTINE Solve()
  sol = 0.0_DFP
  CALL CSRMatrix_CG(obj=mat, sol=sol, rhs=rhs, ipar=ipar, fpar=fpar, &
                    W=W, precond=precond, verbosity=0_I4B)
  CALL Display(val=ipar(1), msg="status, 0 is success = ")
  CALL Display(val=ipar(7), msg="number of products = ")
  CALL Display(val=MAXVAL(ABS(sol - exact)) .LT. 1.0E-6_DFP, &
               msg="error is below 1.0E-6 = ")
END SUBROUTINE Solve

! Each point is connected to its neighbours on the left, right, below and
! above
SUBROUTINE SetMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), PARAMETER :: dx(4) = [-1, 1, 0, 0], dy(4) = [0, 0, -1, 1]
  INTEGER(I4B) :: ix, iy, jx, jy, i, j, k, step
  REAL(DFP) :: coeff, total

  CALL Initiate(obj=obj, nrow=n, ncol=n)

  ! The first step sets the pattern, and the second one sets the values
  DO step = 1, 2
    DO iy = 1, m
      DO ix = 1, m
        i = (iy - 1) * m + ix  ! number of this point
        total = 0.0_DFP
        IF (step .EQ. 1) CALL SetSparsity(obj=obj, row=i, col=[i])
        neighbours: DO k = 1, 4
          jx = ix + dx(k)
          jy = iy + dy(k)
          j = (jy - 1) * m + jx  ! number of the neighbour
          coeff = 2.0_DFP / (1.0_DFP / Kappa(ix) + 1.0_DFP / Kappa(jx))
          total = total + coeff
          ! The value outside the grid is zero
          IF (MIN(jx, jy) .LT. 1 .OR. MAX(jx, jy) .GT. m) CYCLE neighbours
          IF (step .EQ. 1) THEN
            CALL SetSparsity(obj=obj, row=i, col=[j])
          ELSE
            CALL Set(obj=obj, irow=i, icolumn=j, VALUE=-coeff)
          END IF
        END DO neighbours
        IF (step .EQ. 2) CALL Set(obj=obj, irow=i, icolumn=i, VALUE=total)
      END DO
    END DO
    IF (step .EQ. 1) CALL SetSparsity(obj)
  END DO
END SUBROUTINE SetMatrix

! The coefficient of a point
FUNCTION Kappa(ix) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: ix
  REAL(DFP) :: ans
  ans = MERGE(1.0_DFP, 100.0_DFP, ix .LE. m / 2)
END FUNCTION Kappa

END PROGRAM main

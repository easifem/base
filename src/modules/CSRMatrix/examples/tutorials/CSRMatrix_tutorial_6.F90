!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a nonsymmetric system with different solvers
!
! The unknowns are on a grid with 40 x 40 points. The matrix comes from
! diffusion with a flow in the x direction, so it is not symmetric. CG does
! not work for such a matrix.
!
! CSRMatrixLinSolve selects the solver by its code. So a program can read
! the name of the solver from an input file, for example. Read tutorial 5
! first.
!
! It only shows the output of the routines. It is not a test.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolve
USE CSRMatrix_Method, ONLY: CSRMatrixLinSolveInitiate
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE CSRMatrix_Method, ONLY: SetPrecondition
USE Display_Method, ONLY: Display
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: m = 40  ! number of points in x and in y
INTEGER(I4B), PARAMETER :: n = m * m  ! number of unknowns
REAL(DFP), PARAMETER :: rtol = 1.0E-10_DFP  ! relative tolerance

TYPE(CSRMatrix_) :: mat
TYPE(CSRPrecondition_) :: precond
INTEGER(I4B), ALLOCATABLE :: ipar(:)
REAL(DFP), ALLOCATABLE :: fpar(:), W(:)
REAL(DFP) :: rhs(n), sol(n)

CALL SetMatrix(mat)
rhs = 1.0_DFP

CALL Display("## Step 1: without a preconditioner")

! The last argument is the size of the subspace. GMRES restarts after this
! number of steps. For IDR(s), it is s. BiCGStab does not use it.
CALL Solve("BiCGStab", TypeSolverNameOpt%bicgstab, .FALSE., 1_I4B)
CALL Solve("GMRES(20)", TypeSolverNameOpt%gmres, .FALSE., 20_I4B)
CALL Solve("IDR(4)", TypeSolverNameOpt%idrs, .FALSE., 4_I4B)

CALL Display("## Step 2: with ILUT")

! ILUT keeps the largest elements: at most lfil in each row of L and of U.
! It drops elements that are smaller than droptol, relative to the row.
CALL SetPrecondition(obj=mat, precond=precond, name=TypePrecondOpt%ilut, &
                     lfil=5_I4B, droptol=1.0E-3_DFP)
CALL Solve("BiCGStab", TypeSolverNameOpt%bicgstab, .TRUE., 1_I4B)
CALL Solve("GMRES(20)", TypeSolverNameOpt%gmres, .TRUE., 20_I4B)
CALL Solve("IDR(4)", TypeSolverNameOpt%idrs, .TRUE., 4_I4B)

CALL DEALLOCATE(precond)
CALL DEALLOCATE(mat)

CONTAINS

! Solve the system from zero, and display the result
SUBROUTINE Solve(name, code, isPrecond, subspace)
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B), INTENT(IN) :: code  ! code of the solver
  LOGICAL(LGT), INTENT(IN) :: isPrecond  ! use the preconditioner
  INTEGER(I4B), INTENT(IN) :: subspace
  REAL(DFP) :: r(n)

  ! Call this routine again for each solver, because each solver needs
  ! another size of W
  CALL CSRMatrixLinSolveInitiate( &
    ipar=ipar, fpar=fpar, W=W, n=n, solverName=code, maxIter=2000_I4B, &
    rtol=rtol, atol=1.0E-30_DFP, KrylovSubspaceSize=subspace)

  sol = 0.0_DFP
  IF (isPrecond) THEN
    CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, &
                           fpar=fpar, W=W, solverName=code, &
                           precond=precond, verbosity=0_I4B)
  ELSE
    CALL CSRMatrixLinSolve(obj=mat, sol=sol, rhs=rhs, ipar=ipar, &
                           fpar=fpar, W=W, solverName=code, &
                           verbosity=0_I4B)
  END IF

  ! Compute the true residual. In rare cases, BiCG, BiCGPivot, BiCGStab and
  ! TFQMR return 0 in ipar(1), but the solution is wrong.
  r = rhs
  CALL MatVec(obj=mat, x=sol, y=r, addContribution=.TRUE., scale=-1.0_DFP)

  CALL Display(name)
  CALL Display(val=ipar(1), msg="  status, 0 is success = ")
  CALL Display(val=ipar(7), msg="  number of products = ")
  CALL Display(val=NORM2(r) .LT. 2.0_DFP * rtol * NORM2(rhs), &
               msg="  true residual is small = ")
END SUBROUTINE Solve

! Store the matrix in CSR format, row by row
SUBROUTINE SetMatrix(obj)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  ! The neighbours below and on the left, the point, and the neighbours on
  ! the right and above. So the columns are in increasing order.
  INTEGER(I4B), PARAMETER :: dx(5) = [0, -1, 0, 1, 0]
  INTEGER(I4B), PARAMETER :: dy(5) = [-1, 0, 0, 0, 1]
  REAL(DFP), PARAMETER :: val(5) = &
    [-1.0_DFP, -1.4_DFP, 4.0_DFP, -0.6_DFP, -1.0_DFP]
  REAL(DFP) :: A(5 * n)
  INTEGER(I4B) :: IA(n + 1), JA(5 * n), ix, iy, jx, jy, k, nnz

  nnz = 0
  IA(1) = 1
  DO iy = 1, m
    DO ix = 1, m
      neighbours: DO k = 1, 5
        jx = ix + dx(k)
        jy = iy + dy(k)
        IF (MIN(jx, jy) .LT. 1 .OR. MAX(jx, jy) .GT. m) CYCLE neighbours
        nnz = nnz + 1
        JA(nnz) = (jy - 1) * m + jx
        A(nnz) = val(k)
      END DO neighbours
      IA((iy - 1) * m + ix + 1) = nnz + 1
    END DO
  END DO
  CALL Initiate(obj=obj, A=A(1:nnz), IA=IA, JA=JA(1:nnz))
END SUBROUTINE SetMatrix

END PROGRAM main

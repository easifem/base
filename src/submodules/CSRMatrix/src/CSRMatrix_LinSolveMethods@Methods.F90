! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!


SUBMODULE(CSRMatrix_LinSolveMethods) Methods
USE BaseType, ONLY: TypeSolverNameOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: cnvgopt => TypeConvergenceOpt
USE Display_Method, ONLY: Display
USE Display_Method, ONLY: EqualLine
USE InputUtility, ONLY: Input
USE CSRMatrix_MatVecMethods, ONLY: MatVec
USE CSRMatrix_ConstructorMethods, ONLY: CSRMatrixSize => Size
USE CSRMatrix_PreconditionMethods, ONLY: ApplyPrecondition
USE ReallocateUtility, ONLY: Reallocate
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: stderr
USE Sparsekit_IterativeSolverMethods, ONLY: BiCG
USE Sparsekit_IterativeSolverMethods, ONLY: BiCGPivot
USE Sparsekit_IterativeSolverMethods, ONLY: BiCGStab
USE Sparsekit_IterativeSolverMethods, ONLY: CG
USE Sparsekit_IterativeSolverMethods, ONLY: CGNR
USE Sparsekit_IterativeSolverMethods, ONLY: DQGMRES
USE Sparsekit_IterativeSolverMethods, ONLY: FGMRES
USE Sparsekit_IterativeSolverMethods, ONLY: FOM
USE Sparsekit_IterativeSolverMethods, ONLY: GMRES
USE Sparsekit_IterativeSolverMethods, ONLY: IDRS
USE Sparsekit_IterativeSolverMethods, ONLY: MINRES
USE Sparsekit_IterativeSolverMethods, ONLY: PCG
USE Sparsekit_IterativeSolverMethods, ONLY: SolverState_
USE Sparsekit_IterativeSolverMethods, ONLY: TFQMR
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE GetLinSolverNameFromCode
SELECT CASE (code)
CASE (TypeSolverNameOpt%superlu)
  ans = "SUPERLU"
CASE (TypeSolverNameOpt%cg)
  ans = "CG"
CASE (TypeSolverNameOpt%bicg)
  ans = "BICG"
CASE (TypeSolverNameOpt%cgs)
  ans = "CGS"
CASE (TypeSolverNameOpt%bicgstab)
  ans = "BICGSTAB"
CASE (TypeSolverNameOpt%bicgstabl)
  ans = "BICGSTABL"
CASE (TypeSolverNameOpt%gpbicg)
  ans = "GPBICG"
CASE (TypeSolverNameOpt%tfqmr)
  ans = "TFQMR"
CASE (TypeSolverNameOpt%orthomin)
  ans = "ORTHOMIN"
CASE (TypeSolverNameOpt%gmres)
  ans = "GMRES"
CASE (TypeSolverNameOpt%jacobi)
  ans = "JACOBI"
CASE (TypeSolverNameOpt%gs)
  ans = "GS"
CASE (TypeSolverNameOpt%sor)
  ans = "SOR"
CASE (TypeSolverNameOpt%bicgsafe)
  ans = "BICGSAFE"
CASE (TypeSolverNameOpt%cr)
  ans = "CR"
CASE (TypeSolverNameOpt%bicr)
  ans = "BICR"
CASE (TypeSolverNameOpt%crs)
  ans = "CRS"
CASE (TypeSolverNameOpt%bicrstab)
  ans = "BICRSTAB"
CASE (TypeSolverNameOpt%gpbicr)
  ans = "GPBICR"
CASE (TypeSolverNameOpt%bicrsafe)
  ans = "BICRSAFE"
CASE (TypeSolverNameOpt%fgmres)
  ans = "FGMRES"
CASE (TypeSolverNameOpt%idrs)
  ans = "IDRS"
CASE (TypeSolverNameOpt%idr1)
  ans = "IDR1"
CASE (TypeSolverNameOpt%minres)
  ans = "MINRES"
CASE (TypeSolverNameOpt%cocg)
  ans = "COCG"
CASE (TypeSolverNameOpt%cocr)
  ans = "COCR"
CASE (TypeSolverNameOpt%cgnr)
  ans = "CGNR"
CASE (TypeSolverNameOpt%dbicg)
  ans = "DBICG"
CASE (TypeSolverNameOpt%dqgmres)
  ans = "DQGMRES"
CASE DEFAULT
  ans = "NONE"
END SELECT
END PROCEDURE GetLinSolverNameFromCode

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE SetPreconditionOption(IPAR, PRECOND_TYPE)
  INTEGER(I4B), INTENT(INOUT) :: IPAR(:)
  INTEGER(I4B), INTENT(IN) :: PRECOND_TYPE

  SELECT CASE (PRECOND_TYPE)
  CASE (TypePrecondOpt%NONE)
    IPAR(2) = 0
  CASE (TypePrecondOpt%left)
    IPAR(2) = 1
  CASE (TypePrecondOpt%right)
    IPAR(2) = 2
  CASE (TypePrecondOpt%both)
    IPAR(2) = 3
  CASE DEFAULT
#ifdef DEBUG_VER
    CALL Errormsg( &
      msg="No case found for PRECOND_TYPE", &
      file=__FILE__, &
      routine="SetPreconditionOption()", &
      line=__LINE__)
#endif
  END SELECT
END SUBROUTINE SetPreconditionOption


!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE SetMaxIter(IPAR, maxIter)
  INTEGER(I4B), INTENT(INOUT) :: IPAR(:)
  INTEGER(I4B), INTENT(IN) :: maxIter
  IPAR(6) = maxIter
END SUBROUTINE SetMaxIter

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE SetConvergenceType(IPAR, convergenceIn, convergenceType, &
                              relativeToRHS)
  INTEGER(I4B), INTENT(INOUT) :: IPAR(:)
  INTEGER(I4B), INTENT(IN) :: convergenceIn
  INTEGER(I4B), INTENT(IN) :: convergenceType
  LOGICAL(LGT), INTENT(IN) :: relativeToRHS

  IPAR(3) = 1
  SELECT CASE (convergenceType)

  CASE (cnvgopt%absolute)
    IF (convergenceIn .EQ. cnvgopt%sol) THEN
      IPAR(3) = -1
    ELSE IF (convergenceIn .EQ. cnvgopt%res) THEN
      IPAR(3) = 1
    END IF

  CASE (cnvgopt%relative)

    IF (convergenceIn .EQ. cnvgopt%sol) THEN
      IF (relativeToRHS) THEN
        IPAR(3) = -2
      ELSE
        IPAR(3) = -1
      END IF

    ELSE IF (convergenceIn .EQ. cnvgopt%res) THEN
      IF (relativeToRHS) THEN
        IPAR(3) = 2
      ELSE
        IPAR(3) = 1
      END IF
    END IF

  CASE DEFAULT

#ifdef DEBUG_VER
    CALL Errormsg( &
      msg="No case found for convergenceType", &
      file=__FILE__, &
      routine="SetConvergenceType()", &
      line=__LINE__)
#endif

  END SELECT
END SUBROUTINE SetConvergenceType

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE PERFORM_TASK(Amat, y, x, ierr, precond)
  CLASS(CSRMatrix_), INTENT(IN) :: Amat
  !! matrix
  REAL(DFP), INTENT(INOUT) :: y(:)
  !! result
  REAL(DFP), INTENT(IN) :: x(:)
  !! input vector
  INTEGER(I4B), INTENT(IN) :: ierr
  !! task that the solver asks for, `ipar(1)`
  TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
  !! preconditioner, present if the solver can ask for tasks 3 to 6

  SELECT CASE (ierr)
  CASE (1)
    ! MatVec, y=Ax
    CALL Matvec(obj=Amat, y=y, x=x, isTranspose=math%no)

  CASE (2)
    ! Transposed MatVec
    CALL Matvec(obj=Amat, y=y, x=x, isTranspose=math%yes)

  CASE (3, 5)
    ! left and right preconditioner
    CALL ApplyPrecondition(precond=precond, sol=y, rhs=x, &
                           isTranspose=math%no)

  CASE (4, 6)
    ! transposed left and right preconditioner
    CALL ApplyPrecondition(precond=precond, sol=y, rhs=x, &
                           isTranspose=math%yes)

  CASE DEFAULT

#ifdef DEBUG_VER
    CALL Errormsg( &
      msg="No case found for ierr", &
      file=__FILE__, &
      routine="PERFORM_TASK()", &
      line=__LINE__)
#endif

  END SELECT
END SUBROUTINE PERFORM_TASK

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE CHECKERROR(IPAR, FPAR)
  INTEGER(I4B), INTENT(IN) :: IPAR(:)
  REAL(DFP), INTENT(IN) :: FPAR(:)
  INTEGER(I4B) :: ierr

  ierr = IPAR(1)

  SELECT CASE (ierr)
  CASE (-1)
    CALL EqualLine()
    CALL Display(IPAR(7), "Number of Matrix-Vector Multiplication: ")
    CALL Display(FPAR(3), "Initial residual/error norm: ")
    CALL Display(FPAR(4), "Target residual/error norm: ")
    CALL Display(FPAR(6), "Current residual/error norm: ")
    CALL Display(FPAR(5), "Current residual norm: ")
    CALL Display(FPAR(7), "Convergence rate: ")
    CALL EqualLine()
    CALL Display("Termination because iteration number exceeds the limit")
  CASE (-2)
    CALL Display("Return due to insufficient work space")
  CASE (-3)
    CALL Display("Return due to anticipated break-down / divide by zero")
  CASE (-4)
    CALL Display( &
      "The values of `fpar(1)` and `fpar(2)` are both <= 0"// &
      "the valid ranges are 0 <= fpar(1) < 1, 0 <= fpar(2)"// &
      "and they can not be zero at the same time")
  CASE (-9)
    CALL Display( &
      "While trying to detect a break-down, "// &
      "an abnormal number is detected")
  CASE (-10)
    CALL Display( &
      "Return due to some non-numerical reasons, "// &
      "e.g. invalid floating-point numbers etc")
  CASE DEFAULT
    CALL Display( &
      "Unknown error encountered. Cannot read the error message")
  END SELECT
END SUBROUTINE CHECKERROR

!----------------------------------------------------------------------------
!                                                        DisplayConvergence
!----------------------------------------------------------------------------

SUBROUTINE DisplayConvergence(iter, FPAR)
  INTEGER(I4B), INTENT(IN) :: iter
  REAL(DFP), INTENT(IN) :: FPAR(:)

  CALL Display('Convergence is achieved')
  CALL Display(iter, "Number of Matrix-Vector Multiplication: ")
  CALL Display(fpar(3), "Initial residual/error norm: ")
  CALL Display(fpar(4), "Target residual/error norm: ")
  CALL Display(fpar(6), "Current residual/error norm: ")
  CALL Display(fpar(5), "Current residual norm: ")
  CALL Display(fpar(7), "Convergence rate: ")
END SUBROUTINE DisplayConvergence

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> authors: Vikas Sharma, Ph. D.
! date: 16 July 2021
! summary: This subroutine allocates workspace required for linear solver
!
! AllocateWorkSpace
!
! This routine allocates the workspace required for the linear solver

SUBROUTINE AllocateWorkSpace(W, IPAR, solverName, n)
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: W(:)
  INTEGER(I4B), INTENT(INOUT) :: IPAR(:)
  INTEGER(I4B), INTENT(IN) :: solverName
  INTEGER(I4B), INTENT(IN) :: n

  INTEGER(I4B) :: i, m

  SELECT CASE (solverName)
  CASE (TypeSolverNameOpt%cg, TypeSolverNameOpt%cgnr)
    i = 5 * n
    ! CASE (LIS_BICG)
  CASE (TypeSolverNameOpt%bicg)
    i = 7 * n
    ! CASE (LIS_DBICG)
  CASE (TypeSolverNameOpt%dbicg)
    i = 11 * n
    ! CASE (LIS_BICGSTAB)
  CASE (TypeSolverNameOpt%bicgstab)
    i = 8 * n
    ! CASE (LIS_TFQMR)
  CASE (TypeSolverNameOpt%tfqmr)
    i = 11 * n
    ! CASE (LIS_ORTHOMIN, LIS_GMRES)
  CASE (TypeSolverNameOpt%orthomin, TypeSolverNameOpt%gmres)
    ! IPAR(5) is the Krylov subspace size, set by the caller
    m = IPAR(5)
    i = (n + 3) * (m + 2) + (m + 1) * m / 2
    ! CASE (LIS_FGMRES)
  CASE (TypeSolverNameOpt%fgmres)
    m = IPAR(5)
    i = 2 * n * (m + 1) + (m + 1) * m / 2 + 3 * m + 2
    ! CASE (LIS_DQGMRES)
  CASE (TypeSolverNameOpt%dqgmres)
    m = IPAR(5) + 1
    i = n + m * (2 * n + 4)
  CASE (TypeSolverNameOpt%minres)
    i = 9 * n
  CASE (TypeSolverNameOpt%idrs)
    ! IPAR(5) is s, with the same limits as in IDRS
    m = IPAR(5)
    IF (m .LT. 1) m = 4
    m = MIN(m, n)
    i = (3 * m + 4) * n + m * (m + 2)
  CASE DEFAULT
    ! no SPARSKIT workspace size is known for this solver: report it
    ! and give a zero size, so that a solver call returns ipar(1) = -2
    i = 0
    CALL Errormsg( &
      msg="No workspace size for solverName = "// &
      TRIM(GetLinSolverNameFromCode(solverName))// &
      ". Use cg, cgnr, bicg, dbicg, bicgstab, tfqmr, orthomin, "// &
      "gmres, fgmres, dqgmres, minres or idrs.", &
      file=__FILE__, &
      routine="AllocateWorkSpace()", &
      line=__LINE__, unitno=stderr)
  END SELECT
  IPAR(4) = i
  ! Keep a W that is already large enough, so that W is not
  ! reallocated when Initiate is called in a loop
  IF (ALLOCATED(W)) THEN
    IF (SIZE(W) .GE. i) RETURN
  END IF
  CALL Reallocate(W, i)
END SUBROUTINE AllocateWorkSpace

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_LinSolve_Initiate
REAL(DFP), PARAMETER :: default_atol = 1.0D-10, &
                        default_rtol = 1.0D-10
INTEGER(I4B) :: preConditionOption0, convergenceIn0, convergenceType0, &
                maxIter0, solvername0
LOGICAL(LGT) :: relativeToRHS0

! SPARSKIT declares ipar(16) and fpar(16); reallocate shorter arrays
IF (ALLOCATED(ipar)) THEN
  IF (SIZE(ipar) .LT. IPAR_LENGTH) DEALLOCATE (ipar)
END IF
IF (.NOT. ALLOCATED(ipar)) ALLOCATE (ipar(IPAR_LENGTH))

IF (ALLOCATED(fpar)) THEN
  IF (SIZE(fpar) .LT. FPAR_LENGTH) DEALLOCATE (fpar)
END IF
IF (.NOT. ALLOCATED(fpar)) ALLOCATE (fpar(FPAR_LENGTH))

! Clear the state of an earlier solve, e.g. ipar(13)
ipar = 0

preConditionOption0 = Input(option=preconditionOption, &
                            default=TypePrecondOpt%NONE)
! The full preconditioner on both sides would be applied twice
IF (preConditionOption0 .EQ. TypePrecondOpt%both) THEN
  CALL Errormsg( &
    msg="TypePrecondOpt%both is not supported; "// &
    "preconditionOption is set to TypePrecondOpt%right", &
    file=__FILE__, &
    routine="CSRMatrix_LinSolve_Initiate()", &
    line=__LINE__, unitno=stderr)
  preConditionOption0 = TypePrecondOpt%right
END IF
CALL SetPreconditionOption(ipar=ipar, PRECOND_TYPE=preConditionOption0)

convergenceIn0 = Input(option=convergenceIn, default=cnvgopt%res)
convergenceType0 = Input(option=convergenceType, default=cnvgopt%relative)
relativeToRHS0 = Input(option=relativeToRHS, default=math%yes)

! SPARSKIT tests either the residual or the solution, not both
IF (convergenceIn0 .NE. cnvgopt%res .AND. &
    convergenceIn0 .NE. cnvgopt%sol) THEN
  CALL Errormsg( &
    msg="convergenceIn must be TypeConvergenceOpt%res or %sol; "// &
    "convergenceIn is set to TypeConvergenceOpt%res", &
    file=__FILE__, &
    routine="CSRMatrix_LinSolve_Initiate()", &
    line=__LINE__, unitno=stderr)
  convergenceIn0 = cnvgopt%res
END IF

CALL SetConvergenceType(ipar=ipar, convergenceIn=convergenceIn0, &
                        convergenceType=convergenceType0, &
                        relativeToRHS=relativeToRHS0)

IPAR(5) = Input(option=KrylovSubspaceSize, default=5_I4B)

maxIter0 = Input(option=maxIter, default=math%minus_one_i)
CALL SetMaxIter(ipar, maxIter0)

fpar = 0.0_DFP

fpar(1) = Input(option=rtol, default=default_rtol)
fpar(2) = Input(option=atol, default=default_atol)
! SPARSKIT tests norm <= rtol * norm0 + atol; rtol = 0 makes the
! test absolute: norm <= atol
IF (convergenceType0 .EQ. cnvgopt%absolute) fpar(1) = 0.0_DFP
solvername0 = Input(default=TypeSolverNameOpt%cg, option=solverName)

! Always set ipar(4); W grows only when it is too small
CALL AllocateWorkSpace(W, ipar, solvername0, n)
END PROCEDURE CSRMatrix_LinSolve_Initiate

!----------------------------------------------------------------------------
!                                                                 SolveSystem
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a system with one of the iterative solvers
!
! The solver returns when it needs a product or a preconditioner. This
! routine computes it and calls the solver again, until the solver stops.
!
! The state of the solver is a local variable, so nested solves and OpenMP
! threads are safe.

SUBROUTINE SolveSystem(name, obj, sol, rhs, ipar, fpar, W, precond, &
                       verbosity)
  INTEGER(I4B), INTENT(IN) :: name
  !! solver code, a component of `TypeSolverNameOpt`
  CLASS(CSRMatrix_), INTENT(IN) :: obj
  !! square matrix
  REAL(DFP), INTENT(INOUT) :: sol(:)
  !! initial guess on input, solution on output
  REAL(DFP), INTENT(IN) :: rhs(:)
  !! right-hand side
  INTEGER(I4B), INTENT(INOUT) :: ipar(:)
  !! integer parameters of the solver
  REAL(DFP), INTENT(INOUT) :: fpar(:)
  !! real parameters of the solver
  REAL(DFP), INTENT(INOUT) :: W(:)
  !! workspace of the solver
  TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
  !! preconditioner
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
  !! 0 prints no report

  INTEGER(I4B) :: n, side, verbosity0, ix, iy
  REAL(DFP) :: tols(2)
  LOGICAL(LGT) :: isPrecond, isok
  TYPE(SolverState_) :: state

  n = CSRMatrixSize(obj, 1)
  verbosity0 = Input(default=1_I4B, option=verbosity)
  isPrecond = PRESENT(precond)

  ! ipar(2) and the tolerances get their old values back at the end
  side = ipar(2)
  tols = fpar(1:2)

  IF (isPrecond) THEN
    isok = precond%isInitiated .AND. precond%nrow .EQ. n
    IF (.NOT. isok) THEN
      CALL Errormsg( &
        msg="precond is not ready, or its size is not the size of obj", &
        file=__FILE__, routine="SolveSystem()", line=__LINE__, &
        unitno=stderr)
      ipar(1) = -10
      RETURN
    END IF
    IF (side .LT. 1 .OR. side .GT. 2) ipar(2) = 2
    CALL SetLeftTolerance(n=n, rhs=rhs, ipar=ipar, fpar=fpar, W=W, &
                          name=name, precond=precond)

  ELSE IF (side .NE. 0) THEN
    CALL Errormsg( &
      msg="precond is absent; the system is solved without it", &
      file=__FILE__, routine="SolveSystem()", line=__LINE__, &
      unitno=stderr)
    ipar(2) = 0
  END IF

  ipar(1) = 0
  ipar(7) = 1
  fpar(11) = 0.0_DFP

  solveLoop: DO
    SELECT CASE (name)
    CASE (TypeSolverNameOpt%cg)
      ! CG of Sparsekit needs the two halves of the preconditioner
      IF (isPrecond) THEN
        CALL PCG(n, rhs, sol, ipar, fpar, W, state)
      ELSE
        CALL CG(n, rhs, sol, ipar, fpar, W, state)
      END IF

    CASE (TypeSolverNameOpt%bicgstab)
      CALL BiCGStab(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%gmres)
      CALL GMRES(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%cgnr)
      CALL CGNR(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%bicg)
      CALL BiCG(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%dbicg)
      CALL BiCGPivot(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%tfqmr)
      CALL TFQMR(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%orthomin)
      CALL FOM(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%fgmres)
      CALL FGMRES(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%dqgmres)
      CALL DQGMRES(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%minres)
      CALL MINRES(n, rhs, sol, ipar, fpar, W, state)

    CASE (TypeSolverNameOpt%idrs)
      CALL IDRS(n, rhs, sol, ipar, fpar, W, state)

    CASE DEFAULT
      CALL Errormsg( &
        msg="No iterative solver for solverName = "// &
        TRIM(GetLinSolverNameFromCode(name)), &
        file=__FILE__, routine="SolveSystem()", line=__LINE__, &
        unitno=stderr)
      ipar(1) = -10
      EXIT solveLoop
    END SELECT

    IF (ipar(1) .LE. 0) EXIT solveLoop

    ix = ipar(8)
    iy = ipar(9)
    CALL PERFORM_TASK(obj, y=W(iy:iy + n - 1), x=W(ix:ix + n - 1), &
                      ierr=ipar(1), precond=precond)
  END DO solveLoop

  ipar(2) = side
  fpar(1:2) = tols

  IF (verbosity0 .EQ. 0) RETURN

  IF (ipar(1) .LT. 0) THEN
    CALL CHECKERROR(IPAR=ipar, FPAR=fpar)
  ELSE
    CALL DisplayConvergence(ipar(7), fpar)
  END IF
END SUBROUTINE SolveSystem

!----------------------------------------------------------------------------
!                                                            SetLeftTolerance
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Correct the tolerance for a preconditioner from the left
!
! With `ipar(3) = 2`, the solvers test `norm(M^{-1} r)` against
! `rtol * norm(b) + atol`. The two norms can have very different sizes. For
! example, if the matrix has large values, the test is true too early.
! This routine sets the limit to `rtol * norm(M^{-1} b) + atol`.
!
! [[PCG]], [[MINRES]] and [[IDRS]] test the residual of the original system,
! so they need no change.

SUBROUTINE SetLeftTolerance(n, rhs, ipar, fpar, W, name, precond)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of rows
  REAL(DFP), INTENT(IN) :: rhs(:)
  !! right-hand side
  INTEGER(I4B), INTENT(IN) :: ipar(:)
  !! integer parameters of the solver
  REAL(DFP), INTENT(INOUT) :: fpar(:)
  !! `fpar(1)` is the relative and `fpar(2)` is the absolute tolerance
  REAL(DFP), INTENT(INOUT) :: W(:)
  !! workspace, the first `n` entries change
  INTEGER(I4B), INTENT(IN) :: name
  !! solver code
  TYPE(CSRPrecondition_), INTENT(IN) :: precond
  !! preconditioner

  REAL(DFP) :: limit
  LOGICAL(LGT) :: isok

  isok = ipar(2) .EQ. 1 .AND. ipar(3) .EQ. 2 .AND. &
         name .NE. TypeSolverNameOpt%cg .AND. &
         name .NE. TypeSolverNameOpt%minres .AND. &
         name .NE. TypeSolverNameOpt%idrs .AND. SIZE(W) .GE. n .AND. &
         fpar(1) .GT. 0.0_DFP .AND. fpar(1) .LT. 1.0_DFP
  IF (.NOT. isok) RETURN

  CALL ApplyPrecondition(precond=precond, sol=W(1:n), rhs=rhs(1:n))
  limit = fpar(1) * NORM2(W(1:n)) + fpar(2)

  ! the solvers do not accept two zero tolerances
  IF (limit .GT. 0.0_DFP) THEN
    fpar(1) = 0.0_DFP
    fpar(2) = limit
  END IF
END SUBROUTINE SetLeftTolerance

!----------------------------------------------------------------------------
!                                                                       GMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_GMRES
CALL SolveSystem(name=TypeSolverNameOpt%gmres, obj=obj, sol=sol, rhs=rhs, &
                 ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_GMRES

!----------------------------------------------------------------------------
!                                                                          CG
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_CG
CALL SolveSystem(name=TypeSolverNameOpt%cg, obj=obj, sol=sol, rhs=rhs, &
                 ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_CG

!----------------------------------------------------------------------------
!                                                                    BiCGStab
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_BiCGStab
CALL SolveSystem(name=TypeSolverNameOpt%bicgstab, obj=obj, sol=sol, rhs=rhs, &
                 ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_BiCGStab

!----------------------------------------------------------------------------
!                                                                        CGNR
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_CGNR
CALL SolveSystem(name=TypeSolverNameOpt%cgnr, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_CGNR

!----------------------------------------------------------------------------
!                                                                        BiCG
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_BiCG
CALL SolveSystem(name=TypeSolverNameOpt%bicg, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_BiCG

!----------------------------------------------------------------------------
!                                                                   BiCGPivot
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_BiCGPivot
CALL SolveSystem(name=TypeSolverNameOpt%dbicg, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_BiCGPivot

!----------------------------------------------------------------------------
!                                                                       TFQMR
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_TFQMR
CALL SolveSystem(name=TypeSolverNameOpt%tfqmr, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_TFQMR

!----------------------------------------------------------------------------
!                                                                         FOM
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_FOM
CALL SolveSystem(name=TypeSolverNameOpt%orthomin, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_FOM

!----------------------------------------------------------------------------
!                                                                      FGMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_FGMRES
CALL SolveSystem(name=TypeSolverNameOpt%fgmres, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_FGMRES

!----------------------------------------------------------------------------
!                                                                     DQGMRES
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_DQGMRES
CALL SolveSystem(name=TypeSolverNameOpt%dqgmres, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_DQGMRES

!----------------------------------------------------------------------------
!                                                                     MINRES
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_MINRES
CALL SolveSystem(name=TypeSolverNameOpt%minres, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_MINRES

!----------------------------------------------------------------------------
!                                                                       IDRS
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_IDRS
CALL SolveSystem(name=TypeSolverNameOpt%idrs, obj=obj, sol=sol, &
                 rhs=rhs, ipar=ipar, fpar=fpar, W=W, precond=precond, &
                 verbosity=verbosity)
END PROCEDURE CSRMatrix_IDRS

!----------------------------------------------------------------------------
!                                                                    LinSolve
!----------------------------------------------------------------------------

MODULE PROCEDURE CSRMatrix_LinSolve
CALL SolveSystem(name=solverName, obj=obj, sol=sol, rhs=rhs, ipar=ipar, &
                 fpar=fpar, W=W, precond=precond, verbosity=verbosity)
END PROCEDURE CSRMatrix_LinSolve

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

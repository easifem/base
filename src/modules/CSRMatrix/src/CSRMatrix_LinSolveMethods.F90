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

MODULE CSRMatrix_LinSolveMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRMatrixLinSolveInitiate
PUBLIC :: CSRMatrix_GMRES
PUBLIC :: CSRMatrix_CG
PUBLIC :: CSRMatrix_BiCGStab
PUBLIC :: CSRMatrixLinSolve
PUBLIC :: CSRMatrix_CGNR
PUBLIC :: CSRMatrix_BiCG
PUBLIC :: CSRMatrix_BiCGPivot
PUBLIC :: CSRMatrix_TFQMR
PUBLIC :: CSRMatrix_FOM
PUBLIC :: CSRMatrix_FGMRES
PUBLIC :: CSRMatrix_DQGMRES
PUBLIC :: CSRMatrix_MINRES
PUBLIC :: CSRMatrix_IDRS

! SPARSKIT ITSOL declares ipar(16) and fpar(16)
INTEGER(I4B), PARAMETER :: IPAR_LENGTH = 16
INTEGER(I4B), PARAMETER :: FPAR_LENGTH = 16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-14
! summary: Return character name of linear solver from integer code
!
! Returns the upper case name of the linear solver with the given code.
! The code is a component of `TypeSolverNameOpt`.
!
! If the code is not known, the function returns `"NONE"`.
! The module uses it in error messages.
!
! Returns:
!   ans : CHARACTER(15) - solver name, or `"NONE"` for an unknown code

INTERFACE
  MODULE PURE FUNCTION GetLinSolverNameFromCode(code) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: code
    !! solver code, a component of `TypeSolverNameOpt`
    CHARACTER(15) :: ans
    !! solver name, `"NONE"` if `code` is not a known code
  END FUNCTION GetLinSolverNameFromCode
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-14
! summary: Initiate the parameters and workspace of an iterative solver
!
! Sets the parameter arrays `ipar` and `fpar` and the workspace `W`.
! Pass them to [[CSRMatrixLinSolve]], or to the routine of one solver, such as
! [[CSRMatrix_GMRES]], to solve a linear system.
!
! 1. Allocate `ipar` and `fpar` with size 16 if they are not allocated
!    or have fewer than 16 entries. Longer arrays keep their size.
! 2. Set `ipar` and `fpar` to zero.
! 3. Set the preconditioner, the convergence test, the Krylov subspace
!    size, the maximum number of iterations and the tolerances.
! 4. Set `ipar(4)` to the workspace size that the solver `solverName`
!    needs for `n` rows.
! 5. Allocate `W` with this size if `W` is not allocated or is smaller.
!
! The defaults are as follows.
!
! - `solverName`: `TypeSolverNameOpt%cg`
! - `preconditionOption`: `TypePrecondOpt%none`
! - `convergenceIn`: `TypeConvergenceOpt%res`
! - `convergenceType`: `TypeConvergenceOpt%relative`
! - `relativeToRHS`: `.TRUE.`
! - `maxIter`: -1, which sets no limit
! - `KrylovSubspaceSize`: 5
! - `rtol` and `atol`: `1.0D-10`
!
! The solver stops when the tested norm meets this condition.
!
! - A relative test: `norm <= rtol * norm0 + atol`. Here `norm0` is
!   the norm of `rhs` if `relativeToRHS` is true. Otherwise, it is the
!   first norm of the residual or of the change in the solution.
! - An absolute test: `norm <= atol`. The routine sets `fpar(1)` to 0
!   and ignores `rtol`.
!
! @note
! The solvers test either the residual or the solution. A
! `convergenceIn` other than `TypeConvergenceOpt%res` or
! `TypeConvergenceOpt%sol` prints an error, and the routine tests
! the residual.
! @endnote
!
! @note
! A `W` that is already large enough keeps its size and is not
! reallocated. You can call this routine in a loop with the same `W`.
! @endnote
!
! @note
! `preconditionOption` only selects the side. Compute the preconditioner
! with [[SetPrecondition]], and pass it to the solver. The solvers do not
! support both sides. `TypePrecondOpt%both` prints an error, and the
! routine uses `TypePrecondOpt%right` instead.
! @endnote
!
! @warning
! The routine knows the workspace size of these solvers only: `cg`,
! `cgnr`, `bicg`, `dbicg`, `bicgstab`, `tfqmr`, `orthomin`, `gmres`,
! `fgmres`, `dqgmres`, `minres` and `idrs`. For any other `solverName` it
! prints an error and sets `ipar(4)` to 0. A solver call then returns
! `ipar(1) = -2`, which means too little workspace.
! @endwarning
!
! Changes:
!   - 2026-12-08: `ipar(4)` is always set, and `W` grows when it is
!     too small. Before, the routine set both only when `W` was not
!     allocated.
!   - 2026-12-08: An unknown `solverName` gives an error and a zero
!     workspace size. Before, the routine left the size undefined.
!   - 2026-12-08: A preconditioner option gives an error, and
!     `ipar(2)` is 0. Before, the solvers gave wrong results.
!   - 2026-12-08: `ipar` and `fpar` have at least 16 entries, as
!     SPARSKIT declares. Before, the routine allocated 13 entries and
!     kept shorter arrays. `ipar` is now set to zero first.
!   - 2026-12-08: An absolute test sets `rtol` to 0, so the test is
!     `norm <= atol`. Before, the test kept `rtol` and was relative.
!     `convergenceIn = TypeConvergenceOpt%both` now gives an error.
!   - 2026-12-23: `preconditionOption` can be `left` or `right`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixLinSolveInitiate_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/CSRMatrixLinSolveInitiate_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/CSRMatrixLinSolveInitiate_test_3.F90)
! - [test 4](|base|CSRMatrix/examples/CSRMatrixLinSolveInitiate_test_4.F90)
! - [test 5](|base|CSRMatrix/examples/CSRMatrixLinSolveInitiate_test_5.F90)
! - [test 6](|base|CSRMatrix/examples/CSRMatrixLinSolveInitiate_test_6.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_CG]], [[CSRMatrix_GMRES]],
! [[CSRMatrix_BiCGStab]]

INTERFACE CSRMatrixLinSolveInitiate
  MODULE SUBROUTINE CSRMatrix_LinSolve_Initiate( &
    ipar, fpar, W, n, solverName, preConditionOption, convergenceIn, &
    convergenceType, maxIter, KrylovSubspaceSize, rtol, atol, &
    relativeToRHS)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: ipar(:)
    !! integer parameters of the solver, at least 16 entries on return
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: fpar(:)
    !! real parameters of the solver, at least 16 entries on return
    !! `fpar(1)` is `rtol` and `fpar(2)` is `atol`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: W(:)
    !! workspace of the solver, allocated if not allocated or too small
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    INTEGER(I4B), OPTIONAL, INTENT(in) :: solverName
    !! solver code, a component of `TypeSolverNameOpt`
    !! default `TypeSolverNameOpt%cg`
    INTEGER(I4B), OPTIONAL, INTENT(in) :: preconditionOption
    !! preconditioner side, a component of `TypePrecondOpt`
    !! `none`, `left` or `right`
    !! default `TypePrecondOpt%none`
    INTEGER(I4B), OPTIONAL, INTENT(in) :: convergenceIn
    !! quantity that is tested, a component of `TypeConvergenceOpt`
    !! `res` for the residual or `sol` for the solution
    !! default `TypeConvergenceOpt%res`
    INTEGER(I4B), OPTIONAL, INTENT(in) :: convergenceType
    !! kind of test, a component of `TypeConvergenceOpt`
    !! `absolute` or `relative`
    !! default `TypeConvergenceOpt%relative`
    INTEGER(I4B), OPTIONAL, INTENT(in) :: maxIter
    !! maximum number of iterations, default -1 (no limit)
    INTEGER(I4B), OPTIONAL, INTENT(in) :: KrylovSubspaceSize
    !! size of the Krylov subspace, or `s` for `idrs`, default 5
    REAL(DFP), OPTIONAL, INTENT(in) :: rtol
    !! relative tolerance, default `1.0D-10`
    !! ignored (set to 0) for an absolute test
    REAL(DFP), OPTIONAL, INTENT(in) :: atol
    !! absolute tolerance, default `1.0D-10`
    LOGICAL(LGT), OPTIONAL, INTENT(in) :: relativeToRHS
    !! if true, a relative test uses the norm of `rhs` as reference
    !! default `.TRUE.`
  END SUBROUTINE CSRMatrix_LinSolve_Initiate
END INTERFACE CSRMatrixLinSolveInitiate

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-14
! summary: Solve a linear system with the GMRES method
!
! Solves `obj * sol = rhs` with the GMRES method.
! Call [[CSRMatrixLinSolveInitiate]] first to set `ipar`, `fpar` and `W`.
!
! The routine starts from the values in `sol` as the initial guess.
! It overwrites `sol` with the solution.
! It iterates until the convergence test in `ipar` and `fpar` is met.
! It also stops when the iteration limit is reached or an error occurs.
! Then `ipar(1)` is 0 on success and negative on failure, and the routine
! prints a short report. Set `verbosity` to 0 to print nothing.
!
! @note
! Initiate with `solverName` set to `TypeSolverNameOpt%gmres`.
! This sizes `W` for GMRES and uses `KrylovSubspaceSize`.
! @endnote
!
! Pass `precond` to solve with a preconditioner. Make it with
! [[SetPrecondition]]. If `preconditionOption` was `none` in
! [[CSRMatrixLinSolveInitiate]], the routine applies it from the right.
!
! With a preconditioner from the right, the convergence test uses the
! residual of the original system. From the left, it uses the residual and
! the right-hand side after the preconditioner is applied to them. So the
! right side is the safer choice.
!
! @note
! If `precond` is not ready or has the wrong size, the routine prints an
! error. Then `ipar(1)` is -10, and `sol` does not change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_GMRES_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/CSRMatrix_GMRES_test_2.F90)
!
! See also: [[CSRMatrixLinSolveInitiate]], [[CSRMatrix_CG]],
! [[CSRMatrix_BiCGStab]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_GMRES(obj, sol, rhs, ipar, fpar, W, &
                                    precond, verbosity)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(INOUT) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_GMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-14
! summary: Solve a linear system with the conjugate gradient method
!
! Solves `obj * sol = rhs` with the conjugate gradient method.
! Call [[CSRMatrixLinSolveInitiate]] first to set `ipar`, `fpar` and `W`.
!
! The routine starts from the values in `sol` as the initial guess.
! It overwrites `sol` with the solution.
! It iterates until the convergence test in `ipar` and `fpar` is met.
! It also stops when the iteration limit is reached or an error occurs.
! Then `ipar(1)` is 0 on success and negative on failure, and the routine
! prints a short report. Set `verbosity` to 0 to print nothing.
!
! @note
! The matrix must be symmetric and positive definite.
! @endnote
!
! Pass `precond` to solve with a preconditioner. Make it with
! [[SetPrecondition]]. If `preconditionOption` was `none` in
! [[CSRMatrixLinSolveInitiate]], the routine applies it from the right.
!
! With a preconditioner, the routine uses the preconditioned conjugate
! gradient method, see [[PCG]]. The side has no effect. The preconditioner
! must be symmetric and positive definite too. For a symmetric matrix,
! Jacobi, SSOR, ILU0, MILU0 and ILUK are symmetric. ILUT, ILUTP, ILUD and
! ILUDP are not, so do not use them here.
!
! @note
! If `precond` is not ready or has the wrong size, the routine prints an
! error. Then `ipar(1)` is -10, and `sol` does not change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_CG_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/CSRMatrix_CG_test_2.F90)
!
! See also: [[CSRMatrixLinSolveInitiate]], [[CSRMatrix_GMRES]],
! [[CSRMatrix_BiCGStab]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_CG(obj, sol, rhs, ipar, fpar, W, &
                                 precond, verbosity)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(INOUT) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_CG
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-14
! summary: Solve a linear system with the BiCGStab method
!
! Solves `obj * sol = rhs` with the BiCGStab method.
! Call [[CSRMatrixLinSolveInitiate]] first to set `ipar`, `fpar` and `W`.
!
! The routine starts from the values in `sol` as the initial guess.
! It overwrites `sol` with the solution.
! It iterates until the convergence test in `ipar` and `fpar` is met.
! It also stops when the iteration limit is reached or an error occurs.
! Then `ipar(1)` is 0 on success and negative on failure, and the routine
! prints a short report. Set `verbosity` to 0 to print nothing.
!
! @note
! Initiate with `solverName` set to `TypeSolverNameOpt%bicgstab`.
! This sizes `W` for BiCGStab.
! @endnote
!
! Pass `precond` to solve with a preconditioner. Make it with
! [[SetPrecondition]]. If `preconditionOption` was `none` in
! [[CSRMatrixLinSolveInitiate]], the routine applies it from the right.
!
! With a preconditioner from the right, the convergence test uses the
! residual of the original system. From the left, it uses the residual and
! the right-hand side after the preconditioner is applied to them. So the
! right side is the safer choice.
!
! @note
! If `precond` is not ready or has the wrong size, the routine prints an
! error. Then `ipar(1)` is -10, and `sol` does not change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_BiCGStab_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/CSRMatrix_BiCGStab_test_2.F90)
!
! See also: [[CSRMatrixLinSolveInitiate]], [[CSRMatrix_CG]],
! [[CSRMatrix_GMRES]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_BiCGStab(obj, sol, rhs, ipar, fpar, W, &
                                       precond, verbosity)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(INOUT) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_BiCGStab
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with CG on the normal equations
!
! Solves `obj * sol = rhs` with CG on the normal equations, see [[CGNR]].
! Call [[CSRMatrixLinSolveInitiate]] first, with `solverName` set to
! `TypeSolverNameOpt%cgnr`.
!
! The matrix can be nonsymmetric, but it must be nonsingular. The routine
! uses products with the transposed matrix. The method is robust, but it is
! slow if the condition number of the matrix is large.
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_CGNR_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_CG]], [[CSRMatrix_BiCG]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_CGNR(obj, sol, rhs, ipar, fpar, W, &
                                   precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_CGNR
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the biconjugate gradient method
!
! Solves `obj * sol = rhs` with the biconjugate gradient method, see
! [[BiCG]]. Call [[CSRMatrixLinSolveInitiate]] first, with `solverName` set
! to `TypeSolverNameOpt%bicg`.
!
! The matrix can be nonsymmetric. The routine uses products with the
! transposed matrix. [[CSRMatrix_BiCGStab]] does not need them, and it
! usually converges more smoothly.
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_BiCG_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_BiCGStab]],
! [[CSRMatrix_BiCGPivot]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_BiCG(obj, sol, rhs, ipar, fpar, W, &
                                   precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_BiCG
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the BiCG method with partial pivoting
!
! Solves `obj * sol = rhs` with the BiCG method with partial pivoting, see
! [[BiCGPivot]]. Call [[CSRMatrixLinSolveInitiate]] first, with `solverName`
! set to `TypeSolverNameOpt%dbicg`.
!
! The matrix can be nonsymmetric. The routine uses products with the
! transposed matrix. The pivoting avoids some breakdowns of
! [[CSRMatrix_BiCG]].
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_BiCGPivot_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_BiCG]], [[CSRMatrix_BiCGStab]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_BiCGPivot(obj, sol, rhs, ipar, fpar, W, &
                                        precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_BiCGPivot
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the transpose-free QMR method
!
! Solves `obj * sol = rhs` with the transpose-free QMR method, see [[TFQMR]].
! Call [[CSRMatrixLinSolveInitiate]] first, with `solverName` set to
! `TypeSolverNameOpt%tfqmr`.
!
! The matrix can be nonsymmetric. The routine does not use products with the
! transposed matrix.
!
! During the solve, the residual norm is an estimate. The true norm can be
! larger. So the solver computes `rhs - obj * sol` before it stops.
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_TFQMR_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_BiCGStab]],
! [[CSRMatrix_DQGMRES]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_TFQMR(obj, sol, rhs, ipar, fpar, W, &
                                    precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_TFQMR
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the full orthogonalization method
!
! Solves `obj * sol = rhs` with the full orthogonalization method, see
! [[FOM]]. Call [[CSRMatrixLinSolveInitiate]] first, with `solverName` set to
! `TypeSolverNameOpt%orthomin`.
!
! @note
! `TypeSolverNameOpt%fom` is the same code as `TypeSolverNameOpt%orthomin`.
! @endnote
!
! The matrix can be nonsymmetric. The method restarts after
! `KrylovSubspaceSize` iterations.
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_FOM_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_GMRES]], [[CSRMatrix_DQGMRES]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_FOM(obj, sol, rhs, ipar, fpar, W, &
                                  precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_FOM
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the flexible GMRES method
!
! Solves `obj * sol = rhs` with the flexible GMRES method, see [[FGMRES]].
! Call [[CSRMatrixLinSolveInitiate]] first, with `solverName` set to
! `TypeSolverNameOpt%fgmres`.
!
! The matrix can be nonsymmetric. The method restarts after
! `KrylovSubspaceSize` iterations.
!
! The method allows a preconditioner that changes in each iteration. Here the
! preconditioner is fixed, so [[CSRMatrix_GMRES]] gives the same result with
! less memory.
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_FGMRES_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_GMRES]], [[CSRMatrix_DQGMRES]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_FGMRES(obj, sol, rhs, ipar, fpar, W, &
                                     precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_FGMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the direct quasi-GMRES method
!
! Solves `obj * sol = rhs` with the direct quasi-GMRES method, see
! [[DQGMRES]]. Call [[CSRMatrixLinSolveInitiate]] first, with `solverName`
! set to `TypeSolverNameOpt%dqgmres`.
!
! The matrix can be nonsymmetric. `KrylovSubspaceSize` is the number of
! earlier vectors in the orthogonalization. The method does not restart.
!
! The residual norm in the convergence test is an estimate. The true norm can
! be larger.
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_DQGMRES_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_GMRES]], [[CSRMatrix_TFQMR]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_DQGMRES(obj, sol, rhs, ipar, fpar, W, &
                                      precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_DQGMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a symmetric system with the minimum residual method
!
! Solves `obj * sol = rhs` with the minimum residual method, see [[MINRES]].
! Call [[CSRMatrixLinSolveInitiate]] first, with `solverName` set to
! `TypeSolverNameOpt%minres`.
!
! The matrix must be symmetric, but it can be indefinite. So the routine can
! solve saddle point problems, for example. For a positive definite matrix,
! use [[CSRMatrix_CG]].
!
! The preconditioner must be symmetric positive definite, also if the matrix
! is indefinite. Make it with [[SetPrecondition]], with the kind `jacobi` or
! `ssor` and `isPositive=.TRUE.`. The ILU kinds are not positive definite for
! an indefinite matrix. Then `ipar(1)` is -3.
!
! The side of the preconditioner has no effect. The convergence test uses the
! residual of the original system. The other arguments, `ipar(1)` and the
! report work as in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_MINRES_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_CG]], [[SetPrecondition]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_MINRES(obj, sol, rhs, ipar, fpar, W, &
                                     precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! symmetric matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_MINRES
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a linear system with the induced dimension reduction method
!
! Solves `obj * sol = rhs` with the IDR(s) method, see [[IDRS]]. Call
! [[CSRMatrixLinSolveInitiate]] first, with `solverName` set to
! `TypeSolverNameOpt%idrs`.
!
! The matrix can be nonsymmetric. `KrylovSubspaceSize` is `s`, the size of
! the shadow space. Good values are from 1 to 8. A larger value often needs
! fewer products, but more memory. The method does not restart. So it is an
! alternative to [[CSRMatrix_GMRES]] when a restart is too slow.
!
! The side of the preconditioner has no effect. The convergence test uses the
! residual of the original system. The other arguments, `ipar(1)` and the
! report work as in [[CSRMatrix_GMRES]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrix_IDRS_test_1.F90)
!
! See also: [[CSRMatrixLinSolve]], [[CSRMatrix_BiCGStab]],
! [[CSRMatrix_GMRES]]

INTERFACE
  MODULE SUBROUTINE CSRMatrix_IDRS(obj, sol, rhs, ipar, fpar, W, &
                                   precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_IDRS
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  LinSolve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a linear system with the solver of the given code
!
! Solves `obj * sol = rhs`. `solverName` selects the iterative solver. Give
! the same `solverName` to [[CSRMatrixLinSolveInitiate]] first, because it
! sets the size of `W`.
!
! | `solverName` | Routine | Matrix |
! | --- | --- | --- |
! | `cg` | [[CSRMatrix_CG]] | symmetric positive definite |
! | `minres` | [[CSRMatrix_MINRES]] | symmetric, can be indefinite |
! | `cgnr` | [[CSRMatrix_CGNR]] | general, needs products with `A^T` |
! | `bicg` | [[CSRMatrix_BiCG]] | general, needs products with `A^T` |
! | `dbicg` | [[CSRMatrix_BiCGPivot]] | general, needs products with `A^T` |
! | `bicgstab` | [[CSRMatrix_BiCGStab]] | general |
! | `idrs` | [[CSRMatrix_IDRS]] | general |
! | `tfqmr` | [[CSRMatrix_TFQMR]] | general |
! | `orthomin`, `fom` | [[CSRMatrix_FOM]] | general |
! | `gmres` | [[CSRMatrix_GMRES]] | general |
! | `fgmres` | [[CSRMatrix_FGMRES]] | general |
! | `dqgmres` | [[CSRMatrix_DQGMRES]] | general |
!
! The arguments, `ipar(1)`, the report and the preconditioner sides work as
! in [[CSRMatrix_GMRES]]. For `cg`, `minres` and `idrs`, the side has no
! effect, see [[CSRMatrix_CG]], [[CSRMatrix_MINRES]] and [[CSRMatrix_IDRS]].
!
! @note
! For any other `solverName`, the routine prints an error. Then `ipar(1)` is
! -10, and `sol` does not change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixLinSolve_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/CSRMatrixLinSolve_test_2.F90)
!
! See also: [[CSRMatrixLinSolveInitiate]], [[SetPrecondition]]

INTERFACE CSRMatrixLinSolve
  MODULE SUBROUTINE CSRMatrix_LinSolve(obj, sol, rhs, ipar, fpar, W, &
                                       solverName, precond, verbosity)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix in CSR format
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output
    !! size is the number of rows of `obj`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right hand side, same size as `sol`
    INTEGER(I4B), INTENT(INOUT) :: ipar(:)
    !! integer parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: fpar(:)
    !! real parameters made by [[CSRMatrixLinSolveInitiate]]
    REAL(DFP), INTENT(INOUT) :: W(:)
    !! workspace made by [[CSRMatrixLinSolveInitiate]]
    INTEGER(I4B), INTENT(IN) :: solverName
    !! solver code, a component of `TypeSolverNameOpt`
    TYPE(CSRPrecondition_), OPTIONAL, INTENT(IN) :: precond
    !! preconditioner of `obj`, made by [[SetPrecondition]]
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! 0 prints no report, default 1
  END SUBROUTINE CSRMatrix_LinSolve
END INTERFACE CSRMatrixLinSolve

END MODULE CSRMatrix_LinSolveMethods

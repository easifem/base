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

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Direct solver SuperLU for [[CSRMatrix_]]
!
! [[LinSolve]] solves `A X = B` with the SuperLU routine `dgssvx`.
! It stores the SuperLU data in `A%slu`. These data are a copy of the
! matrix in compressed column form, the right-hand sides and the
! options. They also hold the permutations, the scalings and the L and
! U factors.
!
! Later calls can factor a matrix with the same sparsity pattern again.
! They can also reuse the factors for a new right-hand side, with
! `isFactored`. [[SuperluDeallocate]] frees the data.
!
! The other routines are the steps of [[LinSolve]]. All of them need
! the SuperLU library (`USE_SuperLU`). Without it they stop with an
! error.
!
! The solver options of [[LinSolve]] work differently for the four
! specific routines.
!
! - For one right-hand side with a separate `x`, the options apply at
!   every call.
! - For the other three routines, the options apply at the first call
!   only. A later call changes only the factorization mode and the
!   transpose flag.
!
! Changes:
!   - 2026-11-17: the solve keeps the factors for `isFactored`. New
!     argument `isFreeFactors` (easifem/base#358). New docblocks and
!     `obj_` names.

MODULE CSRMatrix_Superlu
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: InitiateSuperluA
PUBLIC :: InitiateSuperluRHS
PUBLIC :: LinSolve
PUBLIC :: SuperluDeallocate

!----------------------------------------------------------------------------
!                                                    InitiateSuperluA@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Copy the matrix to the SuperLU matrix A
!
! Copies the values and the sparsity pattern of `obj` into `obj%slu`.
! It then creates the SuperLU matrix `obj%slu%A` from this copy.
!
! The CSR storage of `obj` is the compressed column storage of its
! transpose. For this reason [[LinSolve]] calls SuperLU with the
! opposite transpose flag.
!
! @note
! `obj` must be an initiated matrix with allocated values. If `obj%slu`
! does not exist, the routine allocates it. The routine stops with an
! error if `obj%slu%A` is already initiated.
! @endnote
!
! `obj` must be square. The transpose trick above holds only for a
! square matrix, and SuperLU solves only square systems. For a matrix
! with `nrow /= ncol` the routine writes an error message and stops.
!
! [[LinSolve]] calls this routine on its first call.
!
! Changes:
!
! - A non-square matrix is an error (easifem/base#1020). Before, the
!   routine built a SuperLU matrix with the wrong shape.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/InitiateSuperluA_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/InitiateSuperluA_test_2.F90)
!
! See also: [[SetSuperluA]], [[LinSolve]]

INTERFACE InitiateSuperluA
  MODULE SUBROUTINE obj_InitiateSuperluA(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_InitiateSuperluA
END INTERFACE InitiateSuperluA

!----------------------------------------------------------------------------
!                                                         SetSuperluA@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Copy new values of the matrix to the SuperLU matrix A
!
! Copies the current values of `obj` into `obj%slu`. The SuperLU matrix
! `obj%slu%A` then holds the new values. The sparsity pattern is not
! copied again.
!
! @note
! Call [[InitiateSuperluA]] first. The sparsity pattern of `obj` must
! not change after that. The routine stops with an error if the sizes
! do not match.
! @endnote
!
! See also: [[InitiateSuperluA]], [[LinSolve]]

INTERFACE SetSuperluA
  MODULE SUBROUTINE obj_SetSuperluA(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_SetSuperluA
END INTERFACE SetSuperluA

!----------------------------------------------------------------------------
!                                                  InitiateSuperluRHS@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Allocate the right-hand sides and the solutions
!
! Stores one right-hand side in `obj%slu` and allocates space for the
! solution. It then creates the SuperLU dense matrices `B` and `X`.
!
! @note
! Initiate `obj` first. If `obj%slu` does not exist, the routine
! allocates it. The `B` and `X` of `obj%slu` must still be empty, and
! `SIZE(rhs)` must equal the number of rows of `obj`. Otherwise the
! routine stops with an error.
! @endnote
!
! [[LinSolve]] calls this routine on its first call.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/InitiateSuperluRHS_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/InitiateSuperluRHS_test_2.F90)
!
! See also: [[SetSuperluRHS]], [[LinSolve]]

INTERFACE InitiateSuperluRHS
  MODULE SUBROUTINE obj_InitiateSuperluRHS1(obj, rhs)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side, `SIZE(rhs)` is the number of rows of the system
  END SUBROUTINE obj_InitiateSuperluRHS1
END INTERFACE InitiateSuperluRHS

!----------------------------------------------------------------------------
!                                                  InitiateSuperluRHS@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Allocate the right-hand sides and the solutions
!
! Stores several right-hand sides in `obj%slu`, one per column of `rhs`.
! It allocates space for the solutions. It then creates the SuperLU
! dense matrices `B` and `X`.
!
! @note
! Initiate `obj` first. If `obj%slu` does not exist, the routine
! allocates it. The `B` and `X` of `obj%slu` must still be empty, and
! `SIZE(rhs, 1)` must equal the number of rows of `obj`. Otherwise the
! routine stops with an error.
! @endnote
!
! [[LinSolve]] calls this routine on its first call.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/InitiateSuperluRHS_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/InitiateSuperluRHS_test_2.F90)
!
! See also: [[SetSuperluRHS]], [[LinSolve]]

INTERFACE InitiateSuperluRHS
  MODULE SUBROUTINE obj_InitiateSuperluRHS2(obj, rhs)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    REAL(DFP), INTENT(IN) :: rhs(:, :)
    !! right-hand sides, one per column, `SIZE(rhs, 1)` is the number
    !! of rows of the system
  END SUBROUTINE obj_InitiateSuperluRHS2
END INTERFACE InitiateSuperluRHS

!----------------------------------------------------------------------------
!                                                       SetSuperluRHS@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Copy new right-hand sides
!
! Copies one new right-hand side into `obj%slu`. The solver uses it in
! the next solve.
!
! If the stored data has another number of right-hand sides, the
! routine resizes it to one. It keeps the factors L and U, so a solve
! with the stored factors still works.
!
! @note
! Call [[InitiateSuperluRHS]] first. `SIZE(rhs)` must equal the number
! of rows of the matrix. Otherwise the routine stops with an error.
! @endnote
!
! Changes:
!   - 2026-12-08: a new number of right-hand sides resizes the stored
!     data. Before, the routine stopped, easifem/base#998
!
! See also: [[InitiateSuperluRHS]], [[LinSolve]]

INTERFACE SetSuperluRHS
  MODULE SUBROUTINE obj_SetSuperluRHS1(obj, rhs)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side, `SIZE(rhs)` is the number of rows of the system
  END SUBROUTINE obj_SetSuperluRHS1
END INTERFACE SetSuperluRHS

!----------------------------------------------------------------------------
!                                                       SetSuperluRHS@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Copy new right-hand sides
!
! Copies several new right-hand sides into `obj%slu`, one per column of
! `rhs`. The solver uses them in the next solve.
!
! If the stored data has another number of right-hand sides, the
! routine resizes it to `SIZE(rhs, 2)`. It keeps the factors L and U,
! so a solve with the stored factors still works.
!
! @note
! Call [[InitiateSuperluRHS]] first. `SIZE(rhs, 1)` must equal the
! number of rows of the matrix. Otherwise the routine stops with an
! error.
! @endnote
!
! Changes:
!   - 2026-12-08: a new number of right-hand sides resizes the stored
!     data. Before, the routine stopped, easifem/base#998
!
! See also: [[InitiateSuperluRHS]], [[LinSolve]]

INTERFACE SetSuperluRHS
  MODULE SUBROUTINE obj_SetSuperluRHS2(obj, rhs)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    REAL(DFP), INTENT(IN) :: rhs(:, :)
    !! right-hand sides, one per column, `SIZE(rhs, 1)` is the number
    !! of rows of the system
  END SUBROUTINE obj_SetSuperluRHS2
END INTERFACE SetSuperluRHS

!----------------------------------------------------------------------------
!                                                         GetSuperluX@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Copy the solution of one right-hand side
!
! Copies the solution stored in `obj%slu` into `x`.
!
! @note
! The solution must exist, so call [[InitiateSuperluRHS]] and solve
! first. `x` must have the size of the system, with one right-hand side.
! Otherwise the routine stops with an error.
! @endnote
!
! See also: [[InitiateSuperluRHS]], [[LinSolve]]

INTERFACE GetSuperluX
  MODULE SUBROUTINE obj_GetSuperluX1(obj, x)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    REAL(DFP), INTENT(INOUT) :: x(:)
    !! solution, `SIZE(x)` is the number of rows of the system
  END SUBROUTINE obj_GetSuperluX1
END INTERFACE GetSuperluX

!----------------------------------------------------------------------------
!                                                         GetSuperluX@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Copy the solutions of several right-hand sides
!
! Copies the solutions stored in `obj%slu` into `x`, one per column.
!
! @note
! The solutions must exist, so call [[InitiateSuperluRHS]] and solve
! first. `x` must have the shape of the right-hand sides. Otherwise the
! routine stops with an error.
! @endnote
!
! See also: [[InitiateSuperluRHS]], [[LinSolve]]

INTERFACE GetSuperluX
  MODULE SUBROUTINE obj_GetSuperluX2(obj, x)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    REAL(DFP), INTENT(INOUT) :: x(:, :)
    !! solutions, one per column, `SIZE(x, 1)` is the number of rows
    !! of the system
  END SUBROUTINE obj_GetSuperluX2
END INTERFACE GetSuperluX

!----------------------------------------------------------------------------
!                                              InitiateSuperluOptions@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Set the default SuperLU options
!
! Sets `obj%slu%options` to the defaults of SuperLU. It then changes
! these options.
!
! 1. Equilibrate the matrix.
! 2. Solve the transposed system, `Trans_t%TRANS`.
! 3. Use the COLAMD column ordering.
! 4. Compute a new factorization, `Fact_t%DOFACT`.
! 5. Refine the solution in double precision.
! 6. Compute the reciprocal pivot growth.
! 7. Use partial pivoting with threshold 1.
! 8. Estimate the condition number.
!
! Use [[SetSuperluOptions]] to change single options afterwards.
!
! See also: [[SetSuperluOptions]], [[LinSolve]]

INTERFACE InitiateSuperluOptions
  MODULE SUBROUTINE obj_InitiateSuperluOptions(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_InitiateSuperluOptions
END INTERFACE InitiateSuperluOptions

!----------------------------------------------------------------------------
!                                                   SetSuperluOptions@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Set SuperLU options
!
! Sets options of SuperLU in `obj%slu%options`. It sets only the options
! that you pass. All others keep their values.
!
! The values of the integer options are the constants of the SuperLU
! Fortran interface, for example `Fact_t%DOFACT`.
!
! See also: [[InitiateSuperluOptions]], [[LinSolve]]
!
! Changes:
!   - 2026-11-18: new argument names `iluDropRule`, `iluDropTol`,
!     `iluFillFactor` and `iluMilu`. They replace `ILU_DropRule`,
!     `ILU_DropTol`, `ILU_FillFactor` and `ILU_MILU`. The other names
!     use `camelCase` too.

INTERFACE SetSuperluOptions
  MODULE SUBROUTINE obj_SetSuperluOptions(obj, fact, equil, colPerm, trans, &
                                          iterRefine, diagPivotThresh, &
                                          symmetricMode, pivotGrowth, &
                                          conditionNumber, rowPerm, &
                                          iluDropRule, iluDropTol, &
                                          iluFillFactor, iluMilu, &
                                          printStat)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fact
    !! factorization mode, `Fact_t%DOFACT`, `Fact_t%SamePattern`,
    !! `Fact_t%SamePattern_SameRowPerm` or `Fact_t%FACTORED`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: equil
    !! equilibrate the matrix, `yes_no_t%YES` or `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: colPerm
    !! column ordering, `Colperm_t%NATURAL`, `Colperm_t%MMD_ATA`,
    !! `Colperm_t%MMD_AT_PLUS_A`, `Colperm_t%COLAMD` or
    !! `Colperm_t%MY_PERMC`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: trans
    !! `Trans_t%NOTRANS`, `Trans_t%TRANS` or `Trans_t%CONJ`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iterRefine
    !! iterative refinement, `IterRefine_t%NOREFINE`,
    !! `IterRefine_t%SLU_SINGLE`, `IterRefine_t%SLU_DOUBLE` or
    !! `IterRefine_t%SLU_EXTRA`
    REAL(DFP), OPTIONAL, INTENT(IN) :: diagPivotThresh
    !! threshold of partial pivoting, between 0 and 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: symmetricMode
    !! symmetric mode, `yes_no_t%YES` or `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pivotGrowth
    !! compute the reciprocal pivot growth, `yes_no_t%YES` or
    !! `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: conditionNumber
    !! estimate the condition number, `yes_no_t%YES` or `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rowPerm
    !! row permutation, a constant of `rowperm_t`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iluDropRule
    !! drop rule of ILU
    REAL(DFP), OPTIONAL, INTENT(IN) :: iluDropTol
    !! drop tolerance of ILU
    REAL(DFP), OPTIONAL, INTENT(IN) :: iluFillFactor
    !! fill factor of ILU
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iluMilu
    !! modified ILU, a constant of `milu_t`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: printStat
    !! print the statistics, `yes_no_t%YES` or `yes_no_t%NO`
  END SUBROUTINE obj_SetSuperluOptions
END INTERFACE SetSuperluOptions

!----------------------------------------------------------------------------
!                                                       SuperluDGSSVX@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Call dgssvx of SuperLU
!
! Solves the system with the SuperLU routine `dgssvx`. It reads the
! options, the matrix, the right-hand sides and the work arrays from
! `obj%slu`. It writes the solutions to `obj%slu`.
!
! The routine keeps the L and U factors in `obj%slu`. The status code
! of `dgssvx` is in `obj%slu%info`. Let `n` be the number of columns.
!
! - `info = 0`: success.
! - `info < 0`: an argument has an illegal value. Nothing is computed.
! - `1 <= info <= n`: `U(info, info)` is exactly zero. L and U exist,
!   but the solution is not computed.
! - `info = n + 1`: the matrix is singular to working precision. The
!   solution is computed.
! - `info > n + 1`: the memory allocation failed.
!
! The flags `isLInitiated`, `isUInitiated` and `isGluInitiated` are set
! only when L and U exist after the call.
!
! @note
! Call [[InitiateSuperluDGSSVXParam]] first. The routine stops with an
! error if a work array is not allocated.
! @endnote
!
! Changes:
!   - 2026-12-08: the flags of L and U are set only when `dgssvx`
!     created them. Before, they were always set, easifem/base#1000
!
! See also: [[InitiateSuperluDGSSVXParam]], [[SuperluDisplayStat]],
! [[LinSolve]]

INTERFACE SuperluDGSSVX
  MODULE SUBROUTINE obj_SuperluDGSSVX(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_SuperluDGSSVX
END INTERFACE SuperluDGSSVX

!----------------------------------------------------------------------------
!                                          InitiateSuperluDGSSVXParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Allocate the work arrays of dgssvx
!
! Allocates the arrays that `dgssvx` needs, in `obj%slu`. These are the
! permutations `perm_c` and `perm_r`, the elimination tree `etree`, the
! scalings `R` and `C`, and the error bounds `ferr` and `berr`.
!
! The sizes follow from the matrix and from the number of right-hand
! sides in `obj%slu%rhs`.
!
! @note
! Call [[InitiateSuperluRHS]] first. The number of right-hand sides
! comes from `obj%slu%rhs`.
! @endnote
!
! See also: [[SuperluDGSSVX]], [[InitiateSuperluRHS]]

INTERFACE InitiateSuperluDGSSVXParam
  MODULE SUBROUTINE obj_InitiateSuperluDGSSVXParam(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_InitiateSuperluDGSSVXParam
END INTERFACE InitiateSuperluDGSSVXParam

!----------------------------------------------------------------------------
!                                                  SuperluDisplayStat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Display the statistics of the last solve
!
! Prints the statistics of the last solve. It prints only if the option
! `PrintStat` is `yes_no_t%YES`. Otherwise it does nothing.
!
! The output has these parts.
!
! 1. The reciprocal pivot growth, if the option `PivotGrowth` is on.
! 2. The condition number, if the option `ConditionNumber` is on.
! 3. The refinement steps and error bounds of each right-hand side, if
!    iterative refinement is on.
! 4. The SuperLU statistics.
! 5. The memory needed, in millions of bytes.
!
! See also: [[SuperluDGSSVX]], [[SetSuperluOptions]]

INTERFACE SuperluDisplayStat
  MODULE SUBROUTINE obj_SuperluDisplayStat(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_SuperluDisplayStat
END INTERFACE SuperluDisplayStat

!----------------------------------------------------------------------------
!                                                   SuperluDeallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Free all SuperLU data of a matrix
!
! Frees all SuperLU data of `obj`. It frees the copy of the matrix, the
! right-hand sides, the solutions and the L and U factors. It also
! frees the work arrays and the statistics. It then deallocates
! `obj%slu`.
!
! Nothing happens if `obj%slu` does not exist. The values of `obj` are
! not changed. A later [[LinSolve]] sets up the SuperLU data again.
!
! The `Deallocate` method of [[CSRMatrix_]] calls this routine.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SuperluDeallocate_test_1.F90)
!
! See also: [[LinSolve]]

INTERFACE SuperluDeallocate
  MODULE SUBROUTINE obj_SuperluDeallocate(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix, `obj%slu` holds the SuperLU data
  END SUBROUTINE obj_SuperluDeallocate
END INTERFACE SuperluDeallocate

!----------------------------------------------------------------------------
!                                                            LinSolve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Solve A X = B with SuperLU, one right-hand side
!
! Solves the linear system `a x = b` with the SuperLU direct solver.
! The solution goes to `x`, and `b` is not changed.
!
! The routine behaves as follows.
!
! 1. On the first call, it sets up the SuperLU data of `a` and factors
!    `a` into L and U.
! 2. On a later call with `isFactored = .TRUE.`, it reuses the stored
!    factors and solves for the new `b`. It ignores new values of `a`.
! 3. On a later call with `isFactored = .FALSE.`, it copies the new
!    values of `a` and factors again. The sparsity pattern of `a` must
!    not change.
!
! The factors stay in memory after the solve. Set `isFreeFactors` to
! `.TRUE.` to free them and save memory. The next call must then use
! `isFactored = .FALSE.`. Otherwise it stops with an error.
!
! A later call may use another number of right-hand sides than the
! first call. The stored factors still work.
!
! The solver options `colPerm` to `printStat` take effect at every call.
! An option that is not present takes its default value.
!
! `info` returns the code of `dgssvx`, see [[SuperluDGSSVX]]. If `info`
! is not present and the code is not zero, the routine writes an error
! message. It does not stop.
!
! If the factorization failed, a later call must use
! `isFactored = .FALSE.`. That call orders and factors `a` again.
!
! @note
! `SIZE(b)` and `SIZE(x)` must equal the number of rows of `a`.
! Otherwise the routine writes an error message, sets `info = -1` and
! returns without solving.
! @endnote
!
! @note
! Build with `USE_SuperLU`. Otherwise the routine stops with an error.
! @endnote
!
! Changes:
!   - 2026-11-17: the solve keeps the L and U factors. Now
!     `isFactored = .TRUE.` works, it crashed before. New argument
!     `isFreeFactors`, easifem/base#358
!   - 2026-11-18: new `camelCase` names for `x`, `a`, `b` and the
!     options
!   - 2026-12-08: the sizes of `b` and `x` are checked,
!     easifem/base#705
!   - 2026-12-08: a later call may change the number of right-hand
!     sides. Before, it stopped with an error, easifem/base#998
!   - 2026-12-08: a nonzero code of `dgssvx` gives an error message
!     when `info` is absent. After a failed factorization the next
!     call factors again, easifem/base#1000
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/LinSolve_test_1.F90)
!   reuse of the factors, one right-hand side
! - [test 2](|base|CSRMatrix/examples/LinSolve_test_2.F90)
!   transpose solve and options
! - [test 3](|base|CSRMatrix/examples/LinSolve_test_3.F90)
!   `b` or `x` of a wrong size
! - [test 4](|base|CSRMatrix/examples/LinSolve_test_4.F90)
!   a new number of right-hand sides
! - [test 6](|base|CSRMatrix/examples/LinSolve_test_6.F90)
!   factoring again after `isFreeFactors`, and a singular matrix
!
! See also: [[SuperluDeallocate]]

INTERFACE LinSolve
  MODULE SUBROUTINE obj_LinSolve1(x, a, b, isTranspose, isFactored, colPerm, &
                                  equil, iterRefine, pivotGrowth, &
                                  diagPivotThresh, conditionNumber, &
                                  symmetricMode, printStat, info, &
                                  isFreeFactors)
    REAL(DFP), INTENT(INOUT) :: x(:)
    !! solution
    TYPE(CSRMatrix_), INTENT(INOUT) :: a
    !! matrix, `a%slu` holds the SuperLU data
    REAL(DFP), INTENT(IN) :: b(:)
    !! right-hand side, not changed
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! solve `transpose(a) x = b` instead, default false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFactored
    !! use the stored factors of the last factorization, default false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: colPerm
    !! column ordering, `Colperm_t%NATURAL`, `Colperm_t%MMD_ATA`,
    !! `Colperm_t%MMD_AT_PLUS_A`, `Colperm_t%COLAMD` or
    !! `Colperm_t%MY_PERMC`, default `Colperm_t%COLAMD`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: equil
    !! equilibrate the matrix, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%YES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iterRefine
    !! iterative refinement, `IterRefine_t%NOREFINE`,
    !! `IterRefine_t%SLU_SINGLE`, `IterRefine_t%SLU_DOUBLE` or
    !! `IterRefine_t%SLU_EXTRA`, default `IterRefine_t%SLU_DOUBLE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pivotGrowth
    !! compute the reciprocal pivot growth, `yes_no_t%YES` or
    !! `yes_no_t%NO`, default `yes_no_t%NO`
    REAL(DFP), OPTIONAL, INTENT(IN) :: diagPivotThresh
    !! threshold of partial pivoting, between 0 and 1, default 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: conditionNumber
    !! estimate the condition number, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: symmetricMode
    !! symmetric mode, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: printStat
    !! print the statistics, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! info of dgssvx, zero on success, -1 if the sizes do not match
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFreeFactors
    !! free the L and U factors after the solve, default false
  END SUBROUTINE obj_LinSolve1
END INTERFACE LinSolve

!----------------------------------------------------------------------------
!                                                            LinSolve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Solve A X = B with SuperLU, several right-hand sides
!
! Solves `a x = b` with the SuperLU direct solver for several
! right-hand sides at once. Each column of `b` is one right-hand side.
! The matching solutions go to the columns of `x`, and `b` is not
! changed.
!
! The routine behaves as follows.
!
! 1. On the first call, it sets up the SuperLU data of `a` and factors
!    `a` into L and U.
! 2. On a later call with `isFactored = .TRUE.`, it reuses the stored
!    factors and solves for the new `b`. It ignores new values of `a`.
! 3. On a later call with `isFactored = .FALSE.`, it copies the new
!    values of `a` and factors again. The sparsity pattern of `a` must
!    not change.
!
! The factors stay in memory after the solve. Set `isFreeFactors` to
! `.TRUE.` to free them and save memory. The next call must then use
! `isFactored = .FALSE.`. Otherwise it stops with an error.
!
! A later call may use another number of right-hand sides than the
! first call. The stored factors still work.
!
! The solver options `colPerm` to `printStat` take effect at every call.
! An option that is not present takes its default value.
!
! @note
! `SIZE(b, 1)` and `SIZE(x, 1)` must equal the number of rows of `a`,
! and `x` must have as many columns as `b`. Otherwise the routine
! writes an error message, sets `info = -1` and returns without
! solving.
! @endnote
!
! @note
! Build with `USE_SuperLU`. Otherwise the routine stops with an error.
! @endnote
!
! Changes:
!   - 2026-11-17: the solve keeps the L and U factors. Now
!     `isFactored = .TRUE.` works, it crashed before. New argument
!     `isFreeFactors`, easifem/base#358
!   - 2026-11-18: new `camelCase` names for `x`, `a`, `b` and the
!     options
!   - 2026-12-08: the shapes of `b` and `x` are checked,
!     easifem/base#705
!   - 2026-12-08: a later call may change the number of right-hand
!     sides. Before, it stopped with an error, easifem/base#998
!   - 2026-12-08: the solver options take effect at every call, as in
!     the version with one right-hand side. Before, a later call
!     ignored them, easifem/base#999
!   - 2026-12-08: a nonzero code of `dgssvx` gives an error message
!     when `info` is absent. After a failed factorization the next
!     call factors again, easifem/base#1000
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/LinSolve_test_1.F90)
!   reuse of the factors, two right-hand sides
! - [test 3](|base|CSRMatrix/examples/LinSolve_test_3.F90)
!   `b` or `x` of a wrong size
! - [test 4](|base|CSRMatrix/examples/LinSolve_test_4.F90)
!   a new number of right-hand sides
! - [test 5](|base|CSRMatrix/examples/LinSolve_test_5.F90)
!   new options on a later call
!
! See also: [[SuperluDeallocate]]

INTERFACE LinSolve
  MODULE SUBROUTINE obj_LinSolve2(x, a, b, isTranspose, isFactored, colPerm, &
                                  equil, iterRefine, pivotGrowth, &
                                  diagPivotThresh, conditionNumber, &
                                  symmetricMode, printStat, info, &
                                  isFreeFactors)
    REAL(DFP), INTENT(INOUT) :: x(:, :)
    !! solutions, one per column
    TYPE(CSRMatrix_), INTENT(INOUT) :: a
    !! matrix, `a%slu` holds the SuperLU data
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! right-hand sides, one per column, not changed
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! solve `transpose(a) x = b` instead, default false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFactored
    !! use the stored factors of the last factorization, default false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: colPerm
    !! column ordering, `Colperm_t%NATURAL`, `Colperm_t%MMD_ATA`,
    !! `Colperm_t%MMD_AT_PLUS_A`, `Colperm_t%COLAMD` or
    !! `Colperm_t%MY_PERMC`, default `Colperm_t%COLAMD`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: equil
    !! equilibrate the matrix, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%YES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iterRefine
    !! iterative refinement, `IterRefine_t%NOREFINE`,
    !! `IterRefine_t%SLU_SINGLE`, `IterRefine_t%SLU_DOUBLE` or
    !! `IterRefine_t%SLU_EXTRA`, default `IterRefine_t%SLU_DOUBLE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pivotGrowth
    !! compute the reciprocal pivot growth, `yes_no_t%YES` or
    !! `yes_no_t%NO`, default `yes_no_t%NO`
    REAL(DFP), OPTIONAL, INTENT(IN) :: diagPivotThresh
    !! threshold of partial pivoting, between 0 and 1, default 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: conditionNumber
    !! estimate the condition number, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: symmetricMode
    !! symmetric mode, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: printStat
    !! print the statistics, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! info of dgssvx, zero on success, -1 if the sizes do not match
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFreeFactors
    !! free the L and U factors after the solve, default false
  END SUBROUTINE obj_LinSolve2
END INTERFACE LinSolve

!----------------------------------------------------------------------------
!                                                            LinSolve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Solve A X = B with SuperLU, solution returned in B
!
! Solves `a x = b` with the SuperLU direct solver. The solution
! overwrites the right-hand side `b`.
!
! The routine behaves as follows.
!
! 1. On the first call, it sets up the SuperLU data of `a` and factors
!    `a` into L and U.
! 2. On a later call with `isFactored = .TRUE.`, it reuses the stored
!    factors and solves for the new `b`. It ignores new values of `a`.
! 3. On a later call with `isFactored = .FALSE.`, it copies the new
!    values of `a` and factors again. The sparsity pattern of `a` must
!    not change.
!
! The factors stay in memory after the solve. Set `isFreeFactors` to
! `.TRUE.` to free them and save memory. The next call must then use
! `isFactored = .FALSE.`. Otherwise it stops with an error.
!
! A later call may use another number of right-hand sides than the
! first call. The stored factors still work.
!
! The solver options `colPerm` to `printStat` take effect at every call.
! An option that is not present takes its default value.
!
! @note
! `SIZE(b)` must equal the number of rows of `a`. Otherwise the routine
! writes an error message, sets `info = -1` and returns without
! solving.
! @endnote
!
! @note
! Build with `USE_SuperLU`. Otherwise the routine stops with an error.
! @endnote
!
! Changes:
!   - 2026-11-17: the solve keeps the L and U factors. Now
!     `isFactored = .TRUE.` works, it crashed before. New argument
!     `isFreeFactors`, easifem/base#358
!   - 2026-11-18: new `camelCase` names for `a`, `b` and the
!     options
!   - 2026-12-08: the size of `b` is checked, easifem/base#705
!   - 2026-12-08: a later call may change the number of right-hand
!     sides. Before, it stopped with an error, easifem/base#998
!   - 2026-12-08: the solver options take effect at every call, as in
!     the version with one right-hand side. Before, a later call
!     ignored them, easifem/base#999
!   - 2026-12-08: a nonzero code of `dgssvx` gives an error message
!     when `info` is absent. After a failed factorization the next
!     call factors again, easifem/base#1000
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/LinSolve_test_1.F90)
!   reuse of the factors, solution returned in `b`
! - [test 3](|base|CSRMatrix/examples/LinSolve_test_3.F90)
!   `b` or `x` of a wrong size
! - [test 4](|base|CSRMatrix/examples/LinSolve_test_4.F90)
!   a new number of right-hand sides
! - [test 5](|base|CSRMatrix/examples/LinSolve_test_5.F90)
!   new options on a later call
!
! See also: [[SuperluDeallocate]]

INTERFACE LinSolve
  MODULE SUBROUTINE obj_LinSolve3(a, b, isTranspose, isFactored, colPerm, &
                                  equil, iterRefine, pivotGrowth, &
                                  diagPivotThresh, conditionNumber, &
                                  symmetricMode, printStat, info, &
                                  isFreeFactors)
    TYPE(CSRMatrix_), INTENT(INOUT) :: a
    !! matrix, `a%slu` holds the SuperLU data
    REAL(DFP), INTENT(INOUT) :: b(:)
    !! right-hand side on entry, solution on return
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! solve `transpose(a) x = b` instead, default false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFactored
    !! use the stored factors of the last factorization, default false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: colPerm
    !! column ordering, `Colperm_t%NATURAL`, `Colperm_t%MMD_ATA`,
    !! `Colperm_t%MMD_AT_PLUS_A`, `Colperm_t%COLAMD` or
    !! `Colperm_t%MY_PERMC`, default `Colperm_t%COLAMD`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: equil
    !! equilibrate the matrix, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%YES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iterRefine
    !! iterative refinement, `IterRefine_t%NOREFINE`,
    !! `IterRefine_t%SLU_SINGLE`, `IterRefine_t%SLU_DOUBLE` or
    !! `IterRefine_t%SLU_EXTRA`, default `IterRefine_t%SLU_DOUBLE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pivotGrowth
    !! compute the reciprocal pivot growth, `yes_no_t%YES` or
    !! `yes_no_t%NO`, default `yes_no_t%NO`
    REAL(DFP), OPTIONAL, INTENT(IN) :: diagPivotThresh
    !! threshold of partial pivoting, between 0 and 1, default 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: conditionNumber
    !! estimate the condition number, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: symmetricMode
    !! symmetric mode, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: printStat
    !! print the statistics, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! info of dgssvx, zero on success, -1 if the sizes do not match
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFreeFactors
    !! free the L and U factors after the solve, default false
  END SUBROUTINE obj_LinSolve3
END INTERFACE LinSolve

!----------------------------------------------------------------------------
!                                                            LinSolve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-26
! summary: Solve A X = B with SuperLU, solutions returned in B
!
! Solves `a x = b` with the SuperLU direct solver for several
! right-hand sides at once. Each column of `b` is one right-hand side.
! The solutions overwrite the columns of `b`.
!
! The routine behaves as follows.
!
! 1. On the first call, it sets up the SuperLU data of `a` and factors
!    `a` into L and U.
! 2. On a later call with `isFactored = .TRUE.`, it reuses the stored
!    factors and solves for the new `b`. It ignores new values of `a`.
! 3. On a later call with `isFactored = .FALSE.`, it copies the new
!    values of `a` and factors again. The sparsity pattern of `a` must
!    not change.
!
! The factors stay in memory after the solve. Set `isFreeFactors` to
! `.TRUE.` to free them and save memory. The next call must then use
! `isFactored = .FALSE.`. Otherwise it stops with an error.
!
! A later call may use another number of right-hand sides than the
! first call. The stored factors still work.
!
! The solver options `colPerm` to `printStat` take effect at every call.
! An option that is not present takes its default value.
!
! @note
! `SIZE(b, 1)` must equal the number of rows of `a`. Otherwise the
! routine writes an error message, sets `info = -1` and returns without
! solving.
! @endnote
!
! @note
! Build with `USE_SuperLU`. Otherwise the routine stops with an error.
! @endnote
!
! Changes:
!   - 2026-11-17: the solve keeps the L and U factors. Now
!     `isFactored = .TRUE.` works, it crashed before. New argument
!     `isFreeFactors`, easifem/base#358
!   - 2026-11-18: new `camelCase` names for `a`, `b` and the
!     options
!   - 2026-12-08: the size of `b` is checked, easifem/base#705
!   - 2026-12-08: a later call may change the number of right-hand
!     sides. Before, it stopped with an error, easifem/base#998
!   - 2026-12-08: the solver options take effect at every call, as in
!     the version with one right-hand side. Before, a later call
!     ignored them, easifem/base#999
!   - 2026-12-08: a nonzero code of `dgssvx` gives an error message
!     when `info` is absent. After a failed factorization the next
!     call factors again, easifem/base#1000
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/LinSolve_test_1.F90)
!   reuse of the factors, two right-hand sides returned in `b`
! - [test 3](|base|CSRMatrix/examples/LinSolve_test_3.F90)
!   `b` or `x` of a wrong size
! - [test 4](|base|CSRMatrix/examples/LinSolve_test_4.F90)
!   a new number of right-hand sides
! - [test 5](|base|CSRMatrix/examples/LinSolve_test_5.F90)
!   new options on a later call
!
! See also: [[SuperluDeallocate]]

INTERFACE LinSolve
  MODULE SUBROUTINE obj_LinSolve4(a, b, isTranspose, isFactored, colPerm, &
                                  equil, iterRefine, pivotGrowth, &
                                  diagPivotThresh, conditionNumber, &
                                  symmetricMode, printStat, info, &
                                  isFreeFactors)
    TYPE(CSRMatrix_), INTENT(INOUT) :: a
    !! matrix, `a%slu` holds the SuperLU data
    REAL(DFP), INTENT(INOUT) :: b(:, :)
    !! right-hand sides on entry, solutions on return, one per column
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! solve `transpose(a) x = b` instead, default false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFactored
    !! use the stored factors of the last factorization, default false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: colPerm
    !! column ordering, `Colperm_t%NATURAL`, `Colperm_t%MMD_ATA`,
    !! `Colperm_t%MMD_AT_PLUS_A`, `Colperm_t%COLAMD` or
    !! `Colperm_t%MY_PERMC`, default `Colperm_t%COLAMD`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: equil
    !! equilibrate the matrix, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%YES`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iterRefine
    !! iterative refinement, `IterRefine_t%NOREFINE`,
    !! `IterRefine_t%SLU_SINGLE`, `IterRefine_t%SLU_DOUBLE` or
    !! `IterRefine_t%SLU_EXTRA`, default `IterRefine_t%SLU_DOUBLE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: pivotGrowth
    !! compute the reciprocal pivot growth, `yes_no_t%YES` or
    !! `yes_no_t%NO`, default `yes_no_t%NO`
    REAL(DFP), OPTIONAL, INTENT(IN) :: diagPivotThresh
    !! threshold of partial pivoting, between 0 and 1, default 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: conditionNumber
    !! estimate the condition number, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: symmetricMode
    !! symmetric mode, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: printStat
    !! print the statistics, `yes_no_t%YES` or `yes_no_t%NO`,
    !! default `yes_no_t%NO`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! info of dgssvx, zero on success, -1 if the sizes do not match
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFreeFactors
    !! free the L and U factors after the solve, default false
  END SUBROUTINE obj_LinSolve4
END INTERFACE LinSolve

END MODULE CSRMatrix_Superlu

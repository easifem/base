! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>
!
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Kesheng John Wu
! date: 2026-12-20
! summary: Iterative solvers with reverse communication
!
! The code is in the submodule `Sparsekit_IterativeSolverMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_IterativeSolverMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CG
PUBLIC :: PCG
PUBLIC :: MINRES
PUBLIC :: CGNR
PUBLIC :: BiCG
PUBLIC :: BiCGStab
PUBLIC :: IDRS
PUBLIC :: TFQMR
PUBLIC :: FOM
PUBLIC :: GMRES
PUBLIC :: DQGMRES
PUBLIC :: FGMRES
PUBLIC :: BiCGPivot

! private helpers
PRIVATE :: InitiateSolver
PRIVATE :: IsBreakdown
PRIVATE :: IsConverged
PRIVATE :: FinalizeSolver
PRIVATE :: GramSchmidt
PRIVATE :: GivensRotation
PRIVATE :: UpdateLU
PRIVATE :: UpdateDirection
PRIVATE :: DotProduct

!----------------------------------------------------------------------------
!                                                                SolverState_
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: State of one solve with a reverse-communication solver
!
! The solvers are [[CG]], [[PCG]], [[MINRES]], [[CGNR]], [[BiCG]],
! [[BiCGStab]], [[IDRS]], [[TFQMR]], [[FOM]], [[GMRES]], [[FGMRES]],
! [[DQGMRES]] and [[BiCGPivot]].
! They do not know the matrix. A solver returns to the caller when it needs a
! product. The caller computes the product and calls the solver again.
!
! Pass a variable of this type as the last argument of the solver. Use the
! same variable for all calls of one solve, and another one for each solve at
! the same time. Nested solves and OpenMP threads are then safe. A new solve
! needs no reset.
!
! Without this argument, each solver has one shared state. Then only one solve
! at a time is possible with this solver.
!
! Set these values before the first call:
!
! - `ipar(1)` is 0 to start a solve.
! - `ipar(2)` is 0 for no preconditioner, 1 for left, 2 for right, 3 for both.
! - `ipar(3)` selects the convergence test, see below.
! - `ipar(4)` is the size of the work array.
! - `ipar(5)` is the size of the Krylov subspace, for the GMRES type solvers,
!   or `s` for [[IDRS]].
! - `ipar(6)` is the maximum number of products. If it is not positive, there
!   is no limit.
! - `fpar(1)` is the relative tolerance, from 0 to less than 1.
! - `fpar(2)` is the absolute tolerance. One of the two must be positive.
! - `fpar(11)` is 0 to count the operations of the solver.
!
! After each call, `ipar(1)` tells the caller what to do. The input vector `u`
! starts at `w(ipar(8))`. Store the result `v` from `w(ipar(9))` on.
!
! | `ipar(1)` | Task |
! | --- | --- |
! | 1 | `v = A u` |
! | 2 | `v = A^T u` |
! | 3 | `v = Ml^{-1} u`, the left preconditioner |
! | 4 | `v = Ml^{-T} u` |
! | 5 | `v = Mr^{-1} u`, the right preconditioner |
! | 6 | `v = Mr^{-T} u` |
! | 10 | Do the convergence test, and set `ipar(11)` to 1 to stop or 0 |
! | 0 | Stop, the solver converged |
! | -1 | Stop, too many products |
! | -2 | Stop, `w` is too small. `ipar(4)` is the size it needs |
! | -3 | Stop, the method broke down |
! | -4 | Stop, the tolerances are wrong |
! | -9 | Stop, the solver found an abnormal number |
! | -10 | Stop for another reason, for example `NaN` values |
!
! `ipar(3)` selects the convergence test. Here `r` is the residual, `dx` is
! the last change of the solution, and `dx1` is the first one. With a
! preconditioner, they belong to the preconditioned system.
!
! | `ipar(3)` | Test |
! | --- | --- |
! | -2 | `norm(dx) <= fpar(1)*norm(rhs) + fpar(2)` |
! | -1 | `norm(dx) <= fpar(1)*norm(dx1) + fpar(2)` |
! | 0 | The solver selects the test |
! | 1 | `norm(r) <= fpar(1)*norm(r0) + fpar(2)`, with the initial `r0` |
! | 2 | `norm(r) <= fpar(1)*norm(rhs) + fpar(2)` |
! | 999 | The caller does the test |
!
! If `fpar(5)` becomes zero, the solver stops for all the tests.
!
! @note
! With `ipar(3) = -1` or `-2`, `ipar(1)` can be 0 with a wrong `sol`. A step
! of length zero also stops the solver. The solver can also continue after it
! found the solution, and rounding errors then spoil `sol`. This is most
! likely with [[DQGMRES]]. Use test 1 or 2 if possible.
! @endnote
!
! At the end, these values describe the solve:
!
! - `ipar(7)` is the number of products.
! - `ipar(12)` is the error code of the orthogonalization.
! - `ipar(13)` is the number of times the solver computed the residual.
! - `fpar(3)` is the initial norm for the test, and `fpar(4)` is its limit.
! - `fpar(5)` is the last residual norm, and `fpar(6)` the last norm of the
!   test.
! - `fpar(7)` is the convergence rate, as a power of 10 for each product.
! - `fpar(11)` is the number of operations, without the products.
!
! The solvers use the other elements. Do not change them during a solve.
!
!```fortran
! ipar = 0
! fpar = 0
! ipar(3) = 1
! ipar(4) = SIZE(w)
! ipar(6) = 100
! fpar(1) = 1.0E-6_DFP
! DO
!   CALL BiCGStab(n, rhs, sol, ipar, fpar, w, state)
!   IF (ipar(1) .NE. 1) EXIT
!   CALL CSRMatVec(n, w(ipar(8):), w(ipar(9):), a, ja, ia)
! END DO
!```
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `solver_state`
!
! See also: [[CSRMatVec]], [[CSRTransposeMatVec]], [[LUSolve]],
! [[LUTransposeSolve]]

TYPE, PUBLIC :: SolverState_
  PRIVATE
  INTEGER(I4B) :: ints(32) = 0
  !! saved integer variables
  REAL(DFP) :: reals(32) = 0.0_DFP
  !! saved real variables
  LOGICAL(LGT) :: logs(8) = .FALSE.
  !! saved logical variables
END TYPE SolverState_

!----------------------------------------------------------------------------
!                                                   CG@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the conjugate gradient method
!
! Solves a linear system with a symmetric positive definite matrix. The method
! is conjugate gradient (CG).
!
! This is not the usual preconditioned CG method. The routine applies CG to
! the preconditioned matrix `Ml^{-1} A Mr^{-1}`. This matrix must also be
! symmetric positive definite. In general, that is not true with a
! preconditioner on one side only. Use [[PCG]] in that case.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Use the norm of the last change if `ipar(3)` is -1 or -2
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-19: Compute the step correctly if `ipar(3)` is 999
!   - 2026-12-20: Renamed from `cg`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CG_test_1.F90)
!
! See also: [[PCG]], [[CGNR]], [[BiCG]], [[GMRES]]

INTERFACE
  MODULE SUBROUTINE CG(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `5*n` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE CG
END INTERFACE

!----------------------------------------------------------------------------
!                                                  PCG@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a system with the preconditioned conjugate gradient method
!
! Solves a linear system with a symmetric positive definite matrix `A`. The
! method is the usual preconditioned conjugate gradient (PCG) method. The
! preconditioner `M` must also be symmetric positive definite.
!
! Use this routine instead of [[CG]] if the caller applies `M^{-1}`. [[CG]]
! needs the two halves of `M`, one on each side.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`. These points are different.
!
! 1. If `ipar(2)` is 0, there is no preconditioner. For all other values, the
!    routine asks for `v = M^{-1} u` with `ipar(1) = 3`. It never asks for the
!    tasks 4, 5 and 6.
! 2. The norms belong to the original system, also with a preconditioner.
! 3. `ipar(1)` is -3 if `M` is not positive definite.
!
! The routine needs `5*n` elements in `w`.
!
! Formula:
!   $$ M^{-1} A x = M^{-1} b $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PCG_test_1.F90)
!
! See also: [[CG]], [[GMRES]], [[ILU0]], [[LUSolve]]

INTERFACE
  MODULE SUBROUTINE PCG(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with `ipar(4)` elements, at least `5*n`
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE PCG
END INTERFACE

!----------------------------------------------------------------------------
!                                              MINRES@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a symmetric system with the minimum residual method
!
! Solves a linear system with a symmetric matrix `A`. The matrix can be
! indefinite, so it can have positive and negative eigenvalues. An example is
! the matrix of a saddle point problem. [[CG]] can fail for such a matrix.
!
! The method is preconditioned MINRES of Paige and Saunders. In each step, it
! gives the smallest residual in the norm of `M^{-1}`. The preconditioner `M`
! must be symmetric positive definite, also if `A` is indefinite.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`. These points are different.
!
! 1. If `ipar(2)` is 0, there is no preconditioner. For all other values, the
!    routine asks for `v = M^{-1} u` with `ipar(1) = 3`. It never asks for the
!    tasks 4, 5 and 6.
! 2. The norms belong to the original system, also with a preconditioner.
!    Then the residual norm can increase in some steps.
! 3. `ipar(1)` is -3 if `M` is not positive definite, or if `A` is singular
!    and the system has no solution.
!
! The routine needs `9*n` elements in `w`.
!
! The residual norm in `fpar(5)` comes from a recurrence. If the condition
! number of `A` is large, the true norm can be larger.
!
! The reference is SIAM J. Numer. Anal., vol. 12, pp. 617-629 (1975).
!
! Formula:
!   $$ \min \| b - A x \|_{M^{-1}} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MINRES_test_1.F90)
!
! See also: [[PCG]], [[CG]], [[GMRES]]

INTERFACE
  MODULE SUBROUTINE MINRES(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with `ipar(4)` elements, at least `9*n`
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE MINRES
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CGNR@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with CG on the normal equations
!
! Solves a linear system with a general nonsingular matrix. The routine
! applies the conjugate gradient method to the normal equations. It needs
! products with the transposed matrix.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Set the limit from the first change if `ipar(3)` is -1
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-20: Renamed from `cgnr`
!
! Formula:
!   $$ A^T A x = A^T b $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CGNR_test_1.F90)
!
! See also: [[CG]], [[BiCG]], [[GMRES]]

INTERFACE
  MODULE SUBROUTINE CGNR(n, rhs, sol, ipar, fpar, wk, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: wk(:)
    !! work array with at least `5*n` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE CGNR
END INTERFACE

!----------------------------------------------------------------------------
!                                                 BiCG@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the biconjugate gradient method
!
! Solves a linear system with a general matrix. The method is biconjugate
! gradient (BiCG). It needs products with the transposed matrix.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! If `ipar(3)` is 1 or 2, the routine computes `b - A x` again before it
! returns `ipar(1) = 0`. This needs one more product. If the norm is still too
! large, it starts again from the last `sol`. After several restarts without
! progress, `ipar(1)` is -10.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Use the norm of the last change if `ipar(3)` is -1 or -2
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-19: Finish the update of `sol` after a breakdown
!   - 2026-12-20: Renamed from `bcg`
!   - 2026-12-24: Compute the residual again before a success is reported
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/BiCG_test_1.F90)
! - [test 2](|base|Sparsekit/examples/BiCG_test_2.F90)
!
! See also: [[BiCGPivot]], [[BiCGStab]], [[CG]]

INTERFACE
  MODULE SUBROUTINE BiCG(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `7*n` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE BiCG
END INTERFACE

!----------------------------------------------------------------------------
!                                             BiCGStab@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the stabilized BiCG method
!
! Solves a linear system with a general matrix. The method is BiCGStab. It
! does not need the transposed matrix, and it converges more smoothly than
! [[BiCG]].
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! If `ipar(3)` is 1 or 2, the routine computes `b - A x` again before it
! returns `ipar(1) = 0`. This needs one more product. If the norm is still too
! large, it starts again from the last `sol`. After several restarts without
! progress, `ipar(1)` is -10.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-20: Renamed from `bcgstab`
!   - 2026-12-24: Compute the residual again before a success is reported
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/BiCGStab_test_1.F90)
! - [test 2](|base|Sparsekit/examples/BiCGStab_test_2.F90)
!
! See also: [[BiCG]], [[TFQMR]], [[GMRES]]

INTERFACE
  MODULE SUBROUTINE BiCGStab(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(n, 8)
    !! work array with at least `8*n` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE BiCGStab
END INTERFACE

!----------------------------------------------------------------------------
!                                                IDRS@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Solve a system with the induced dimension reduction method
!
! Solves a linear system with a general matrix `A`. The method is IDR(s) of
! Sonneveld and van Gijzen, in the version with bi-orthogonal vectors. It
! does not need the transposed matrix.
!
! The number `s` in `ipar(5)` is the size of the shadow space. A larger `s`
! often needs fewer products, but more memory and more work for each product.
! Good values are from 1 to 8. If `ipar(5)` is less than 1, then `s` is 4.
! It is never larger than `n`. With `s = 1`, the method is similar to
! [[BiCGStab]]. It is then very slow if `A` is almost skew-symmetric.
!
! The memory does not grow during the solve, and the method does not restart.
! So it is an alternative to [[GMRES]] when a restart is too slow.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`. These points are different.
!
! 1. If `ipar(2)` is 0, there is no preconditioner. For all other values, the
!    routine asks for `v = M^{-1} u` with `ipar(1) = 3`. It never asks for the
!    tasks 4, 5 and 6.
! 2. The norms belong to the original system, also with a preconditioner.
!
! The routine needs `(3*s + 4)*n + s*(s + 2)` elements in `w`.
!
! The residual comes from a recurrence. It can be wrong after a step with a
! large residual. So if `ipar(3)` is 1 or 2, the routine computes `b - A x`
! before it stops, and `fpar(5)` is the true norm. This needs one more
! product. If the norm is still too large, the routine continues with the
! computed residual.
!
! @note
! `ipar(1)` is -10 if the computed residual does not become small enough
! after several restarts. Then the tolerance is too small for the rounding
! errors.
! @endnote
!
! @note
! If `ipar(3)` is -1, -2 or 999, the routine does not compute the residual
! again.
! @endnote
!
! The shadow space is random, but it is the same in each solve. So the same
! input gives the same solution.
!
! The references are SIAM J. Sci. Comput., vol. 31, pp. 1035-1062 (2008), and
! ACM Trans. Math. Softw., vol. 38, article 5 (2011).
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/IDRS_test_1.F90)
!
! See also: [[BiCGStab]], [[GMRES]], [[TFQMR]]

INTERFACE
  MODULE SUBROUTINE IDRS(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]].
    !! `ipar(5)` is `s`
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with `ipar(4)` elements, at least
    !! `(3*s + 4)*n + s*(s + 2)`
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE IDRS
END INTERFACE

!----------------------------------------------------------------------------
!                                                TFQMR@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the transpose-free QMR method
!
! Solves a linear system with a general matrix. The method is transpose-free
! quasi-minimum residual (TFQMR). It does not need the transposed matrix.
!
! During the solve, the residual norm in `fpar(5)` is an estimate. The true
! norm can be larger.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! If `ipar(3)` is 1 or 2, the routine computes `b - A x` again before it
! returns `ipar(1) = 0`. This needs one more product. If the norm is still too
! large, it starts again from the last `sol`. After several restarts without
! progress, `ipar(1)` is -10.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Use the norm of the last change if `ipar(3)` is -1 or -2
!   - 2026-12-19: Set the limit from the first change if `ipar(3)` is -1
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-20: Renamed from `tfqmr`
!   - 2026-12-24: Compute the residual again before a success is reported
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/TFQMR_test_1.F90)
! - [test 2](|base|Sparsekit/examples/TFQMR_test_2.F90)
!
! See also: [[BiCGStab]], [[DQGMRES]], [[GMRES]]

INTERFACE
  MODULE SUBROUTINE TFQMR(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `11*n` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE TFQMR
END INTERFACE

!----------------------------------------------------------------------------
!                                                  FOM@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the full orthogonalization method
!
! Solves a linear system with a general matrix. The method is full
! orthogonalization (FOM).
!
! `ipar(5)` is the size `m` of the Krylov subspace. The default is 15, for
! `ipar(5)` of 1 or less. The routine restarts after `m` iterations.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! @warning
! If the matrix is singular, `ipar(1)` can be 0 with a wrong `sol`. Compute
! the residual in this case.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-20: Renamed from `fom`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/FOM_test_1.F90)
!
! See also: [[GMRES]], [[FGMRES]], [[DQGMRES]]

INTERFACE
  MODULE SUBROUTINE FOM(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `n*(m + 2) + m*(m + 1)/2 + 3*m + 2` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE FOM
END INTERFACE

!----------------------------------------------------------------------------
!                                                GMRES@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the GMRES method
!
! Solves a linear system with a general matrix. The method is generalized
! minimum residual (GMRES).
!
! `ipar(5)` is the size `m` of the Krylov subspace. The default is 15, for
! `ipar(5)` of 1 or less. The routine restarts after `m` iterations.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! @warning
! If the matrix is singular, `ipar(1)` can be 0 with a wrong `sol`. Compute
! the residual in this case.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-20: Renamed from `gmres`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GMRES_test_1.F90)
!
! See also: [[FGMRES]], [[DQGMRES]], [[FOM]], [[ILUGMRES]]

INTERFACE
  MODULE SUBROUTINE GMRES(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `n*(m + 2) + m*(m + 1)/2 + 3*m + 2` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE GMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                              DQGMRES@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the direct quasi-GMRES method
!
! Solves a linear system with a general matrix. The method is direct
! quasi-GMRES (DQGMRES). The right preconditioner can change in each
! iteration.
!
! `ipar(5)` is the number `m` of earlier vectors used for the
! orthogonalization. The default is 15, for `ipar(5)` of 1 or less. The
! routine does not restart, and updates `sol` in each iteration.
!
! The residual norm in `fpar(5)` is an estimate. The true norm can be larger.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! @warning
! If the matrix is singular, `ipar(1)` can be 0 with a wrong `sol`. Compute
! the residual in this case.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-20: Renamed from `dqgmres`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/DQGMRES_test_1.F90)
!
! See also: [[GMRES]], [[FGMRES]], [[TFQMR]]

INTERFACE
  MODULE SUBROUTINE DQGMRES(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `n + (m + 1)*(2*n + 4)` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE DQGMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                               FGMRES@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Kesheng John Wu
! date: 1993
! summary: Solve a system with the flexible GMRES method
!
! Solves a linear system with a general matrix. The method is flexible GMRES.
! The right preconditioner can change in each iteration. The routine needs
! more memory than [[GMRES]].
!
! `ipar(5)` is the size `m` of the Krylov subspace. The default is 15, for
! `ipar(5)` of 1 or less. The routine restarts after `m` iterations.
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! @warning
! If the matrix is singular, `ipar(1)` can be 0 with a wrong `sol`. Compute
! the residual in this case.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-20: Renamed from `fgmres`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/FGMRES_test_1.F90)
!
! See also: [[GMRES]], [[DQGMRES]]

INTERFACE
  MODULE SUBROUTINE FGMRES(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `2*n*(m + 1) + m*(m + 1)/2 + 3*m + 2`
    !! elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE FGMRES
END INTERFACE

!----------------------------------------------------------------------------
!                                            BiCGPivot@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1983-08
! summary: Solve a system with BiCG and partial pivoting
!
! Solves a linear system with a general matrix. The method is biconjugate
! gradient with partial pivoting. It needs products with the transposed
! matrix.
!
! The reference is SIAM J. Sci. Stat. Comput., vol. 5, pp. 203-228 (1984).
!
! The routine uses reverse communication. [[SolverState_]] describes the
! protocol, and the meaning of `ipar` and `fpar`.
!
! If `ipar(3)` is 1 or 2, the routine computes `b - A x` again before it
! returns `ipar(1) = 0`. This needs one more product. If the norm is still too
! large, it starts again from the last `sol`. After several restarts without
! progress, `ipar(1)` is -10.
!
! Changes:
!
!   - 1986-07-03: Changed by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept an exact initial guess
!   - 2026-12-19: Return `ipar(1) = 0` if the solution is exact
!   - 2026-12-19: Use the norm of the last change if `ipar(3)` is -1 or -2
!   - 2026-12-19: Set the correct limit if `ipar(3)` is -1
!   - 2026-12-19: Respect `ipar(6)` if `ipar(3)` is 999
!   - 2026-12-19: Return a valid `sol` after a breakdown
!   - 2026-12-20: Renamed from `dbcg`
!   - 2026-12-24: Compute the residual again before a success is reported
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/BiCGPivot_test_1.F90)
! - [test 2](|base|Sparsekit/examples/BiCGPivot_test_2.F90)
!
! See also: [[BiCG]], [[BiCGStab]]

INTERFACE
  MODULE SUBROUTINE BiCGPivot(n, rhs, sol, ipar, fpar, w, state)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of unknowns
    REAL(DFP), INTENT(IN) :: rhs(n)
    !! right-hand side
    REAL(DFP), INTENT(INOUT) :: sol(n)
    !! On entry, it is the initial guess.
    !! At the end, it is the approximate solution.
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    !! integer parameters and status, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    !! real parameters and norms, see [[SolverState_]]
    REAL(DFP), INTENT(INOUT) :: w(:)
    !! work array with at least `11*n` elements.
    !! Do not change it between the calls.
    TYPE(SolverState_), INTENT(INOUT), OPTIONAL :: state
    !! state of this solve.
    !! If it is absent, the solver uses one shared state.
  END SUBROUTINE BiCGPivot
END INTERFACE

INTERFACE
  MODULE SUBROUTINE UpdateLU(np, umm, beta, ypiv, u, permut, full)
    IMPLICIT NONE
    REAL(DFP), INTENT(OUT) :: umm
    REAL(DFP), INTENT(IN) :: beta
    LOGICAL(LGT), INTENT(IN) :: full
    INTEGER(I4B), INTENT(IN) :: np
    REAL(DFP), INTENT(INOUT) :: ypiv(:)
    REAL(DFP), INTENT(INOUT) :: u(:)
    LOGICAL(LGT), INTENT(INOUT) :: permut(:)
  END SUBROUTINE UpdateLU
  MODULE SUBROUTINE UpdateDirection(n, p, np, lbp, indp, y, u, usav, flops)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: lbp
    INTEGER(I4B), INTENT(IN) :: n
    REAL(DFP), INTENT(INOUT) :: flops
    INTEGER(I4B), INTENT(IN) :: np
    INTEGER(I4B), INTENT(INOUT) :: indp
    REAL(DFP), INTENT(INOUT) :: p(n, lbp)
    REAL(DFP), INTENT(INOUT) :: y(:)
    REAL(DFP), INTENT(IN) :: u(:)
    REAL(DFP), INTENT(INOUT) :: usav(:)
  END SUBROUTINE UpdateDirection
  MODULE SUBROUTINE GivensRotation(x, y, c, s)
    IMPLICIT NONE
    REAL(DFP), INTENT(INOUT) :: x
    REAL(DFP), INTENT(INOUT) :: y
    REAL(DFP), INTENT(INOUT) :: c
    REAL(DFP), INTENT(INOUT) :: s
  END SUBROUTINE GivensRotation
  MODULE LOGICAL(LGT) FUNCTION IsConverged(n, ipar, mvpi, fpar, r, delx, sx)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: mvpi
    REAL(DFP), INTENT(IN) :: sx
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    REAL(DFP), INTENT(IN) :: r(n)
    REAL(DFP), INTENT(IN) :: delx(n)
  END FUNCTION IsConverged
  MODULE SUBROUTINE FinalizeSolver(n, ipar, fpar, sol, delx)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    REAL(DFP), INTENT(INOUT) :: sol(n)
    REAL(DFP), INTENT(IN) :: delx(n)
  END SUBROUTINE FinalizeSolver
  MODULE LOGICAL(LGT) FUNCTION IsBreakdown(alpha, ipar)
    IMPLICIT NONE
    REAL(DFP), INTENT(IN) :: alpha
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
  END FUNCTION IsBreakdown
  MODULE SUBROUTINE InitiateSolver(ipar, fpar, wksize, dsc, lp, rp, wk)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: wksize
    INTEGER(I4B), INTENT(IN) :: dsc
    LOGICAL(LGT), INTENT(INOUT) :: lp
    LOGICAL(LGT), INTENT(INOUT) :: rp
    INTEGER(I4B), INTENT(INOUT) :: ipar(16)
    REAL(DFP), INTENT(INOUT) :: fpar(16)
    REAL(DFP), INTENT(INOUT) :: wk(wksize)
  END SUBROUTINE InitiateSolver
  MODULE SUBROUTINE GramSchmidt(full, lda, n, m, ind, ops, vec, hh, ierr)
    IMPLICIT NONE
    LOGICAL(LGT), INTENT(IN) :: full
    INTEGER(I4B), INTENT(IN) :: lda
    INTEGER(I4B), INTENT(IN) :: m
    INTEGER(I4B), INTENT(IN) :: n
    INTEGER(I4B), INTENT(IN) :: ind
    INTEGER(I4B), INTENT(INOUT) :: ierr
    REAL(DFP), INTENT(INOUT) :: ops
    REAL(DFP), INTENT(INOUT) :: hh(m)
    REAL(DFP), INTENT(INOUT) :: vec(lda, m)
  END SUBROUTINE GramSchmidt
  MODULE FUNCTION DotProduct(n, x, y)
    IMPLICIT NONE
    INTEGER(I4B), INTENT(IN) :: n
    REAL(DFP) :: DotProduct
    REAL(DFP), INTENT(IN) :: x(:)
    REAL(DFP), INTENT(IN) :: y(:)
  END FUNCTION DotProduct
END INTERFACE

END MODULE Sparsekit_IterativeSolverMethods

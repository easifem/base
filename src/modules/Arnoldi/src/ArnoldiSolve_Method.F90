! This program is a part of EASIFEM library
! Copyright (C) 2020-2026 Vikas Sharma, Ph.D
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
! Derived from ARPACK, Copyright (c) 1996-2008 Rice University.
! Developed by D.C. Sorensen, R.B. Lehoucq, C. Yang, and K. Maschhoff.
! See src/modules/Arnoldi/LICENSE for the ARPACK (BSD) license.

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve an eigenvalue problem without reverse communication
!
! This module runs the loop around `Iterate`. The caller gives procedures for
! the matrix products instead.
!
! 1. `Initiate` of the solver sets the problem.
! 2. `Solve` runs until the solver is done.
! 3. `GetEigenPairs` of the solver returns the result.

MODULE ArnoldiSolve_Method
USE ArnoldiTypes, ONLY: Arnoldi_
USE ArnoldiTypes, ONLY: ComplexArnoldi_
USE ArnoldiTypes, ONLY: SymLanczos_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: ComplexOperator
PUBLIC :: RealOperator
PUBLIC :: Solve

!----------------------------------------------------------------------------
!                                                               RealOperator
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: A procedure that computes `y = Op(x)` for real vectors

ABSTRACT INTERFACE
  SUBROUTINE RealOperator(x, y)
    IMPORT :: DFP
    REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
    !! input vector
    REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: y(:)
    !! result, all entries must be set
  END SUBROUTINE RealOperator
END INTERFACE

!----------------------------------------------------------------------------
!                                                            ComplexOperator
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: A procedure that computes `y = Op(x)` for complex vectors

ABSTRACT INTERFACE
  SUBROUTINE ComplexOperator(x, y)
    IMPORT :: DFPC
    COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: x(:)
    !! input vector
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: y(:)
    !! result, all entries must be set
  END SUBROUTINE ComplexOperator
END INTERFACE

!----------------------------------------------------------------------------
!                                                              Solve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve a real symmetric problem
!
! Runs the solver until it is done.
!
! OP depends on the mode of the solver. The procedures have to compute:
!
! | Mode | Problem | `applyA` | `solveOp` | `applyB` |
! |---|---|---|---|---|
! | 1 | `A x = lambda x` | `y = A x` | - | - |
! | 2 | `A x = lambda M x` | `y = A x` | `y = inv(M) x` | `y = M x` |
! | 3 | `A x = lambda M x` | - | `y = inv(A - sigma M) x` | `y = M x` |
! | 4 | `K x = lambda G x` | - | `y = inv(K - sigma G) x` | `y = K x` |
! | 5 | `A x = lambda M x` | `y = (A + sigma M) x` | `y = inv(A - sigma M) x` | `y = M x` |
!
! In mode 3 without B (`isGeneralized = .FALSE.`), `applyB` is not needed.
!
! If the mode needs a procedure that is not present, `obj%info` is `-20`. If
! the solver has `isUserShift`, `obj%info` is `-21`, because only [[Iterate]]
! can ask for shifts. The other values of `obj%info` are those of
! [[Iterate]].
!
! @note
! The arguments can be internal procedures. They then have access to the
! matrices of the calling procedure.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/Solve_test_1.F90)

INTERFACE Solve
  MODULE SUBROUTINE obj_Solve1(obj, applyA, solveOp, applyB)
    TYPE(SymLanczos_), INTENT(INOUT) :: obj
    !! solver, after `Initiate`
    PROCEDURE(RealOperator), OPTIONAL :: applyA
    !! multiplies by A
    PROCEDURE(RealOperator), OPTIONAL :: solveOp
    !! solves a linear system
    PROCEDURE(RealOperator), OPTIONAL :: applyB
    !! multiplies by B
  END SUBROUTINE obj_Solve1
END INTERFACE Solve

!----------------------------------------------------------------------------
!                                                              Solve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve a real nonsymmetric problem
!
! Runs the solver until it is done.
!
! OP depends on the mode of the solver. The procedures have to compute:
!
! | Mode | Problem | `applyA` | `solveOp` | `applyB` |
! |---|---|---|---|---|
! | 1 | `A x = lambda x` | `y = A x` | - | - |
! | 2 | `A x = lambda M x` | `y = A x` | `y = inv(M) x` | `y = M x` |
! | 3 | `A x = lambda M x` | - | `y = inv(A - sigma M) x` | `y = M x` |
!
! For a complex `sigma`, `solveOp` returns the real part of the solution in
! mode 3, and the imaginary part in mode 4. The rest of mode 4 is the same as
! in mode
! 3.
!
! In mode 3 without B (`isGeneralized = .FALSE.`), `applyB` is not needed.
!
! If the mode needs a procedure that is not present, `obj%info` is `-20`. If
! the solver has `isUserShift`, `obj%info` is `-21`, because only [[Iterate]]
! can ask for shifts. The other values of `obj%info` are those of
! [[Iterate]].
!
! @note
! The arguments can be internal procedures. They then have access to the
! matrices of the calling procedure.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/Solve_test_1.F90)

INTERFACE Solve
  MODULE SUBROUTINE obj_Solve2(obj, applyA, solveOp, applyB)
    TYPE(Arnoldi_), INTENT(INOUT) :: obj
    !! solver, after `Initiate`
    PROCEDURE(RealOperator), OPTIONAL :: applyA
    !! multiplies by A
    PROCEDURE(RealOperator), OPTIONAL :: solveOp
    !! solves a linear system
    PROCEDURE(RealOperator), OPTIONAL :: applyB
    !! multiplies by B
  END SUBROUTINE obj_Solve2
END INTERFACE Solve

!----------------------------------------------------------------------------
!                                                              Solve@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solve a complex problem
!
! Runs the solver until it is done.
!
! OP depends on the mode of the solver. The procedures have to compute:
!
! | Mode | Problem | `applyA` | `solveOp` | `applyB` |
! |---|---|---|---|---|
! | 1 | `A x = lambda x` | `y = A x` | - | - |
! | 2 | `A x = lambda M x` | `y = A x` | `y = inv(M) x` | `y = M x` |
! | 3 | `A x = lambda M x` | - | `y = inv(A - sigma M) x` | `y = M x` |
!
! In mode 3 without B (`isGeneralized = .FALSE.`), `applyB` is not needed.
!
! If the mode needs a procedure that is not present, `obj%info` is `-20`. If
! the solver has `isUserShift`, `obj%info` is `-21`, because only [[Iterate]]
! can ask for shifts. The other values of `obj%info` are those of
! [[Iterate]].
!
! @note
! The arguments can be internal procedures. They then have access to the
! matrices of the calling procedure.
! @endnote
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/Solve_test_1.F90)

INTERFACE Solve
  MODULE SUBROUTINE obj_Solve3(obj, applyA, solveOp, applyB)
    TYPE(ComplexArnoldi_), INTENT(INOUT) :: obj
    !! solver, after `Initiate`
    PROCEDURE(ComplexOperator), OPTIONAL :: applyA
    !! multiplies by A
    PROCEDURE(ComplexOperator), OPTIONAL :: solveOp
    !! solves a linear system
    PROCEDURE(ComplexOperator), OPTIONAL :: applyB
    !! multiplies by B
  END SUBROUTINE obj_Solve3
END INTERFACE Solve

END MODULE ArnoldiSolve_Method

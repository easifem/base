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
! summary: Data types of the Arnoldi and Lanczos solvers
!
! These types will move into `BaseType` when the project joins easifemBase.

MODULE ArnoldiTypes
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Arnoldi_
PUBLIC :: ArnoldiBase_
PUBLIC :: ArnoldiTaskOpt_
PUBLIC :: ComplexArnoldi_
PUBLIC :: SymLanczos_
PUBLIC :: TypeArnoldiTaskOpt

!----------------------------------------------------------------------------
!                                                            ArnoldiTaskOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Tasks that a solver gives to the caller
!
! The solvers never see the matrix. They return to the caller with a task, and
! continue at the next call. The values are those of `IDO` in ARPACK.

TYPE :: ArnoldiTaskOpt_
  INTEGER(I4B) :: start = 0
  !! the solver has not started
  INTEGER(I4B) :: applyOpInit = -1
  !! compute `y = OP * x`, column `ibx` of `workd` is not set
  INTEGER(I4B) :: applyOp = 1
  !! compute `y = OP * x`, column `ibx` of `workd` holds `B * x`
  INTEGER(I4B) :: applyB = 2
  !! compute `y = B * x`
  INTEGER(I4B) :: getShifts = 3
  !! give `numShift` shifts
  INTEGER(I4B) :: done = 99
  !! the solver has finished
END TYPE ArnoldiTaskOpt_

TYPE(ArnoldiTaskOpt_), PARAMETER :: TypeArnoldiTaskOpt = ArnoldiTaskOpt_()

!----------------------------------------------------------------------------
!                                                               ArnoldiBase_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Settings, results and state that all solvers share
!
! ARPACK keeps the state in `SAVE` variables, so only one solve can run at a
! time. Here the state belongs to the object. Several solves can run together.
!
! The components after `rnorm` are internal.

TYPE :: ArnoldiBase_
  INTEGER(I4B) :: n = 0
  !! size of the problem
  INTEGER(I4B) :: nev = 0
  !! number of wanted eigenvalues
  INTEGER(I4B) :: ncv = 0
  !! number of basis vectors, the columns of `v`
  CHARACTER(2) :: which = "LM"
  !! which eigenvalues are wanted
  INTEGER(I4B) :: mode = 1
  !! type of problem, 1 to 5, see `Initiate`
  LOGICAL(LGT) :: isGeneralized = .FALSE.
  !! true if the problem has a matrix B
  LOGICAL(LGT) :: isUserShift = .FALSE.
  !! true if the caller gives the shifts
  INTEGER(I4B) :: maxIter = 0
  !! largest number of restart iterations
  REAL(DFP) :: tol = 0.0_DFP
  !! relative accuracy of the eigenvalues
  INTEGER(I4B) :: info = 0
  !! result code, see `Iterate`
  INTEGER(I4B) :: numConverged = 0
  !! number of converged eigenvalues
  INTEGER(I4B) :: numIter = 0
  !! number of restart iterations
  INTEGER(I4B) :: factorSize = 0
  !! size of the factorization, if it could not be completed
  INTEGER(I4B) :: numOp = 0
  !! number of products with OP
  INTEGER(I4B) :: numB = 0
  !! number of products with B
  INTEGER(I4B) :: numReorth = 0
  !! number of reorthogonalizations
  INTEGER(I4B) :: numRefine = 0
  !! number of iterative refinements
  INTEGER(I4B) :: numRestart = 0
  !! number of restarts with a new random vector
  REAL(DFP) :: timeOp = 0.0_DFP
  !! CPU time between a request for OP and the next call
  REAL(DFP) :: timeB = 0.0_DFP
  !! CPU time between a request for B and the next call
  REAL(DFP) :: timeTotal = 0.0_DFP
  !! CPU time of the whole solve
  INTEGER(I4B) :: ix = 0
  !! column of `workd` with the vector to multiply
  INTEGER(I4B) :: iy = 0
  !! column of `workd` for the result
  INTEGER(I4B) :: ibx = 0
  !! column of `workd` with B times the vector to multiply
  INTEGER(I4B) :: numShift = 0
  !! number of shifts to give
  REAL(DFP) :: rnorm = 0.0_DFP
  !! B-norm of the residual
  INTEGER(I4B) :: seed(4) = [1, 3, 5, 7]
  !! state of the random number generator
  LOGICAL(LGT) :: isStartVec = .FALSE.
  !! true if the caller gave the starting vector
  INTEGER(I4B) :: task = 0
  !! last task given to the caller
  LOGICAL(LGT) :: isBasisLost = .FALSE.
  !! true if `GetEigenPairs` has overwritten `v`
  INTEGER(I4B) :: stage = 0
  !! next step of the restart loop
  INTEGER(I4B) :: kev = 0
  !! current number of kept vectors
  INTEGER(I4B) :: np = 0
  !! current number of shifts
  INTEGER(I4B) :: extendStage = 0
  !! next step of the factorization
  INTEGER(I4B) :: jj = 0
  !! current column of the factorization
  INTEGER(I4B) :: numTry = 0
  !! number of attempts to restart
  INTEGER(I4B) :: numPass = 0
  !! number of refinement passes for this column
  LOGICAL(LGT) :: isRestart = .FALSE.
  !! true if this column needed a new random vector
  REAL(DFP) :: wnorm = 0.0_DFP
  !! norm before orthogonalization
  REAL(DFP) :: betaj = 0.0_DFP
  !! subdiagonal entry of this column
  INTEGER(I4B) :: startStage = 0
  !! next step of the starting vector
  INTEGER(I4B) :: startPass = 0
  !! number of orthogonalizations of the starting vector
  REAL(DFP) :: startNorm = 0.0_DFP
  !! norm before orthogonalization of the starting vector
  REAL(DFP) :: clockStart = 0.0_DFP
  !! CPU time at the first call
  REAL(DFP) :: clockTask = 0.0_DFP
  !! CPU time at the last return
END TYPE ArnoldiBase_

!----------------------------------------------------------------------------
!                                                                SymLanczos_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solver for real symmetric problems
!
! See also: [[SymLanczos_Method]]

TYPE, EXTENDS(ArnoldiBase_) :: SymLanczos_
  REAL(DFP), ALLOCATABLE :: resid(:)
  !! residual vector, size `n`
  REAL(DFP), ALLOCATABLE :: v(:, :)
  !! basis vectors, `n` by `ncv`
  REAL(DFP), ALLOCATABLE :: workd(:, :)
  !! work vectors, `n` by 3, used to exchange vectors with the caller
  REAL(DFP), ALLOCATABLE :: h(:, :)
  !! tridiagonal matrix, `ncv` by 2: subdiagonal, then diagonal
  REAL(DFP), ALLOCATABLE :: ritz(:)
  !! Ritz values
  REAL(DFP), ALLOCATABLE :: bounds(:)
  !! error bounds of the Ritz values
  REAL(DFP), ALLOCATABLE :: shifts(:)
  !! shifts, given by the caller if `isUserShift` is true
  REAL(DFP), ALLOCATABLE :: q(:, :)
  !! rotations, `ncv` by `ncv`
  REAL(DFP), ALLOCATABLE :: ritz0(:)
  !! Ritz values in the order of `h`
  REAL(DFP), ALLOCATABLE :: bounds0(:)
  !! error bounds in the order of `h`
END TYPE SymLanczos_

!----------------------------------------------------------------------------
!                                                                   Arnoldi_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solver for real nonsymmetric problems
!
! See also: [[Arnoldi_Method]]

TYPE, EXTENDS(ArnoldiBase_) :: Arnoldi_
  REAL(DFP), ALLOCATABLE :: resid(:)
  !! residual vector, size `n`
  REAL(DFP), ALLOCATABLE :: v(:, :)
  !! basis vectors, `n` by `ncv`
  REAL(DFP), ALLOCATABLE :: workd(:, :)
  !! work vectors, `n` by 3, used to exchange vectors with the caller
  REAL(DFP), ALLOCATABLE :: h(:, :)
  !! upper Hessenberg matrix, `ncv` by `ncv`
  REAL(DFP), ALLOCATABLE :: ritzr(:)
  !! real parts of the Ritz values
  REAL(DFP), ALLOCATABLE :: ritzi(:)
  !! imaginary parts of the Ritz values
  REAL(DFP), ALLOCATABLE :: bounds(:)
  !! error estimates of the Ritz values
  REAL(DFP), ALLOCATABLE :: shiftr(:)
  !! real parts of the shifts, given by the caller if `isUserShift` is true
  REAL(DFP), ALLOCATABLE :: shifti(:)
  !! imaginary parts of the shifts
  REAL(DFP), ALLOCATABLE :: q(:, :)
  !! rotations, `ncv` by `ncv`
  REAL(DFP), ALLOCATABLE :: ritzr0(:)
  !! real parts of the Ritz values in the order of `h`
  REAL(DFP), ALLOCATABLE :: ritzi0(:)
  !! imaginary parts of the Ritz values in the order of `h`
  REAL(DFP), ALLOCATABLE :: bounds0(:)
  !! error estimates in the order of `h`
END TYPE Arnoldi_

!----------------------------------------------------------------------------
!                                                            ComplexArnoldi_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Solver for complex problems
!
! See also: [[ComplexArnoldi_Method]]

TYPE, EXTENDS(ArnoldiBase_) :: ComplexArnoldi_
  COMPLEX(DFPC), ALLOCATABLE :: resid(:)
  !! residual vector, size `n`
  COMPLEX(DFPC), ALLOCATABLE :: v(:, :)
  !! basis vectors, `n` by `ncv`
  COMPLEX(DFPC), ALLOCATABLE :: workd(:, :)
  !! work vectors, `n` by 3, used to exchange vectors with the caller
  COMPLEX(DFPC), ALLOCATABLE :: h(:, :)
  !! upper Hessenberg matrix, `ncv` by `ncv`
  COMPLEX(DFPC), ALLOCATABLE :: ritz(:)
  !! Ritz values
  COMPLEX(DFPC), ALLOCATABLE :: bounds(:)
  !! error estimates of the Ritz values
  COMPLEX(DFPC), ALLOCATABLE :: shifts(:)
  !! shifts, given by the caller if `isUserShift` is true
  COMPLEX(DFPC), ALLOCATABLE :: q(:, :)
  !! rotations, `ncv` by `ncv`
  COMPLEX(DFPC), ALLOCATABLE :: ritz0(:)
  !! Ritz values in the order of `h`
  COMPLEX(DFPC), ALLOCATABLE :: bounds0(:)
  !! error estimates in the order of `h`
END TYPE ComplexArnoldi_

END MODULE ArnoldiTypes

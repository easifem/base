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
! summary: Arnoldi solver for complex eigenvalue problems
!
! The solver finds a few eigenvalues and eigenvectors of a large matrix. It
! is the implicitly restarted Arnoldi method of ARPACK, `znaupd` and
! `zneupd`.
!
! The solver never sees the matrix. It asks the caller for products:
!
! 1. `Initiate` sets the problem.
! 2. `Iterate` runs until it needs a product, and returns a task.
! 3. The caller does the task and calls `Iterate` again, until it is done.
! 4. `GetEigenPairs` returns the eigenvalues and the eigenvectors.

MODULE ComplexArnoldi_Method
USE ArnoldiTypes, ONLY: ComplexArnoldi_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: ApplyShifts
PUBLIC :: DEALLOCATE
PUBLIC :: GetEigenPairs
PUBLIC :: GetNumConverged
PUBLIC :: GetRitzValues
PUBLIC :: GetShifts
PUBLIC :: Initiate
PUBLIC :: Iterate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Set the problem and allocate the arrays
!
! Sets the problem and allocates the arrays.
! If an argument is wrong, `obj%info` is negative and `Iterate` returns at
! once.
!
! The number `mode` selects the operator OP and the matrix B:
!
! 1. `A x = lambda x`, with OP = A and B = I.
! 2. `A x = lambda M x`, with OP = inv(M) A and B = M.
! 3. `A x = lambda M x`, with OP = inv(A - sigma M) M and B = M.
!    This finds the eigenvalues near `sigma`.
!
! @note
! The solver finds eigenvalues of OP. In mode 3, use `which = "LM"` to find
! the eigenvalues of the problem that are closest to `sigma`.
! @endnote
!
! The values of `obj%info` are:
!
! - `-1`: `n` is not positive
! - `-2`: `nev` is not positive
! - `-3`: `ncv` is not between `nev + 1` and `n`
! - `-4`: `maxIter` is not positive
! - `-5`: `which` is wrong
! - `-10`: `mode` is wrong
! - `-11`: `mode` is 1 and `isGeneralized` is true
! - `-14`: the size of `startVec` is not `n`
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/ComplexArnoldi_Iterate_test_1.F90)
!
! See also: [[Iterate]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate1(obj, n, nev, which, ncv, mode, &
                                  isGeneralized, maxIter, tol, startVec, &
                                  isUserShift)
    TYPE(ComplexArnoldi_), INTENT(INOUT) :: obj
    !! solver, its old content is lost
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the problem
    INTEGER(I4B), INTENT(IN) :: nev
    !! number of wanted eigenvalues
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `"LM"`, `"SM"`: largest, smallest magnitude
    !! `"LR"`, `"SR"`: largest, smallest real part
    !! `"LI"`, `"SI"`: largest, smallest imaginary part
    !! default is `"LM"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ncv
    !! number of basis vectors
    !! default is `2 * nev + 1`, at least 20, at most `n`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: mode
    !! type of problem, default is 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isGeneralized
    !! true if B is not the identity
    !! default is true for all modes except 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! largest number of restart iterations, default is 300
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! relative accuracy of the eigenvalues
    !! if it is not positive, machine precision is used, this is the default
    COMPLEX(DFPC), OPTIONAL, INTENT(IN) :: startVec(:)
    !! starting vector of size `n`, default is a random vector
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUserShift
    !! if true, the caller gives the shifts
    !! default is false
  END SUBROUTINE obj_Initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                              DEALLOCATE@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Deallocate the arrays and reset the solver

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    TYPE(ComplexArnoldi_), INTENT(INOUT) :: obj
    !! solver
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                     Iterate@IterateMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Run the solver until it needs something from the caller
!
! Runs the solver until it needs something from the caller.
! Do the task, then call `Iterate` again. Stop when the task is `done`.
!
! The tasks are components of `TypeArnoldiTaskOpt`:
!
! - `applyOpInit`: set `obj%workd(:, obj%iy)` to OP times
!   `obj%workd(:, obj%ix)`.
! - `applyOp`: the same. In mode 3, B times the vector is already in
!   `obj%workd(:, obj%ibx)`.
! - `applyB`: set `obj%workd(:, obj%iy)` to B times `obj%workd(:, obj%ix)`.
! - `getShifts`: put `obj%numShift` shifts in `obj%shifts`.
! - `done`: the solver has finished, look at `obj%info`.
!
! The values of `obj%info` are:
!
! - `0`: success
! - `1`: `maxIter` was reached, `obj%numConverged` eigenvalues converged
! - `3`: no shifts could be applied, a larger `ncv` may help
! - `-8`: the small eigenvalue problem failed
! - `-9`: the starting vector is zero
! - `-9999`: the factorization stopped at the size `obj%factorSize`
! - other negative values: see [[Initiate]]
!
! This is the ARPACK routine `znaupd` and `cnaupd`.
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/ComplexArnoldi_Iterate_test_1.F90)
!
! See also: [[Initiate]], [[GetEigenPairs]]

INTERFACE Iterate
  MODULE SUBROUTINE obj_Iterate1(obj, task)
    TYPE(ComplexArnoldi_), INTENT(INOUT) :: obj
    !! solver
    INTEGER(I4B), INTENT(OUT) :: task
    !! what the caller has to do
  END SUBROUTINE obj_Iterate1
END INTERFACE Iterate

!----------------------------------------------------------------------------
!                                                 GetEigenPairs@EigenMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Get the eigenvalues and the eigenvectors
!
! Returns the converged eigenvalues.
! If `z` is present, it returns the eigenvectors too. Their 2-norm is not
! exactly 1 in a generalized problem.
! Call it once, after `Iterate` is done.
!
! In mode 3, the result is for the original problem, not for OP.
!
! @warning
! If `z` is present, the routine overwrites the basis in `obj%v`. A second
! call with `z` gives `info = -18`.
! @endwarning
!
! The values of `info` are:
!
! - `0`: success
! - `1`: the Schur form could not be reordered
! - `-8`: the Schur form of the small matrix failed
! - `-9`: the eigenvectors of the small matrix failed
! - `-14`: the solver has not finished, it failed, or nothing converged
! - `-15`: the number of converged eigenvalues differs from the one in
!   `Iterate`
! - `-18`: the basis is no longer available
! - `-19`: an output array is too small
!
! This is the ARPACK routine `zneupd` and `cneupd`.
!
! Examples
!
! - [test 1](|base|Arnoldi/examples/ComplexArnoldi_Iterate_test_1.F90)

INTERFACE GetEigenPairs
  MODULE SUBROUTINE obj_GetEigenPairs1(obj, d, z, sigma, bounds, info)
    TYPE(ComplexArnoldi_), INTENT(INOUT) :: obj
    !! solver
    COMPLEX(DFPC), INTENT(INOUT) :: d(:)
    !! eigenvalues, in the first `obj%numConverged` entries
    COMPLEX(DFPC), CONTIGUOUS, OPTIONAL, INTENT(INOUT) :: z(:, :)
    !! eigenvectors, one per column
    !! the number of rows should be `obj%n`
    COMPLEX(DFPC), OPTIONAL, INTENT(IN) :: sigma
    !! shift of mode 3, default is 0
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: bounds(:)
    !! error estimate of each eigenvalue
    INTEGER(I4B), INTENT(OUT) :: info
    !! result code
  END SUBROUTINE obj_GetEigenPairs1
END INTERFACE GetEigenPairs

!----------------------------------------------------------------------------
!                                                 GetRitzValues@ShiftMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Eigenvalues of the Hessenberg matrix and their error estimates
!
! This is the ARPACK routine `zneigh` and `cneigh`.

INTERFACE GetRitzValues
  MODULE SUBROUTINE GetRitzValues1(rnorm, h, ritz, bounds, q, info)
    REAL(DFP), INTENT(IN) :: rnorm
    !! norm of the residual
    COMPLEX(DFPC), INTENT(IN) :: h(:, :)
    !! square upper Hessenberg matrix
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: ritz(:)
    !! Ritz values
    COMPLEX(DFPC), INTENT(INOUT) :: bounds(:)
    !! error estimates
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: q(:, :)
    !! on return, the normalized eigenvectors of `h`
    INTEGER(I4B), INTENT(OUT) :: info
    !! 0 on success
  END SUBROUTINE GetRitzValues1
END INTERFACE GetRitzValues

!----------------------------------------------------------------------------
!                                                     GetShifts@ShiftMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Select the unwanted Ritz values as shifts
!
! Sorts the Ritz values, so that the `kev` wanted values are at the end.
! If `shifts` is present, it returns the first `np` values as shifts. The
! shifts with the largest error estimates come first.
!
! This is the ARPACK routine `zngets` and `cngets`.

INTERFACE GetShifts
  MODULE PURE SUBROUTINE GetShifts1(which, kev, np, ritz, bounds, &
                                    shifts)
    CHARACTER(*), INTENT(IN) :: which
    !! wanted values, see [[Initiate]]
    INTEGER(I4B), INTENT(IN) :: kev
    !! number of wanted values
    INTEGER(I4B), INTENT(IN) :: np
    !! number of unwanted values
    COMPLEX(DFPC), INTENT(INOUT) :: ritz(:)
    !! Ritz values
    COMPLEX(DFPC), INTENT(INOUT) :: bounds(:)
    !! error estimates, they move together with the Ritz values
    COMPLEX(DFPC), OPTIONAL, INTENT(INOUT) :: shifts(:)
    !! shifts, in the first `np` entries
  END SUBROUTINE GetShifts1
END INTERFACE GetShifts

!----------------------------------------------------------------------------
!                                               GetNumConverged@ShiftMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Count the Ritz values that have converged
!
! Returns the number of Ritz values whose error estimate is at most `tol`
! times their magnitude. Values close to zero use a small positive number
! instead of the magnitude.
!
! In ARPACK, this is a part of `znaup2` and `cnaup2`.

INTERFACE GetNumConverged
  MODULE PURE FUNCTION GetNumConverged1(ritz, bounds, tol) &
    RESULT(ans)
    COMPLEX(DFPC), INTENT(IN) :: ritz(:)
    !! Ritz values
    COMPLEX(DFPC), INTENT(IN) :: bounds(:)
    !! error estimates
    REAL(DFP), INTENT(IN) :: tol
    !! relative accuracy
    INTEGER(I4B) :: ans
  END FUNCTION GetNumConverged1
END INTERFACE GetNumConverged

!----------------------------------------------------------------------------
!                                                   ApplyShifts@ShiftMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Compress the factorization with implicit shifts
!
! Applies the shifts to a factorization with `kev` plus the number of shifts
! vectors. The result is a factorization with `kev` vectors. The unwanted
! directions, given by the shifts, are filtered out of it.
!
! This is the ARPACK routine `znapps` and `cnapps`.

INTERFACE ApplyShifts
  MODULE SUBROUTINE ApplyShifts1(kev, shifts, v, h, resid, q, &
                                 workd)
    INTEGER(I4B), INTENT(IN) :: kev
    !! number of vectors to keep
    COMPLEX(DFPC), INTENT(IN) :: shifts(:)
    !! shifts
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: v(:, :)
    !! basis vectors
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: h(:, :)
    !! upper Hessenberg matrix
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: resid(:)
    !! residual vector
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: q(:, :)
    !! on return, the product of the rotations
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: workd(:, :)
    !! workspace, at least 2 columns
  END SUBROUTINE ApplyShifts1
END INTERFACE ApplyShifts

END MODULE ComplexArnoldi_Method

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
! summary: Methods that the Arnoldi and Lanczos solvers share

MODULE ArnoldiBase_Method
USE ArnoldiTypes, ONLY: ArnoldiBase_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: GetBNorm
PUBLIC :: GetStartVector
PUBLIC :: orthTol
PUBLIC :: RequestProduct
PUBLIC :: StartClock
PUBLIC :: StopClock

REAL(DFP), PARAMETER :: orthTol = REAL(0.717, DFP)
!! A vector is orthogonalized again if its norm drops below this factor.
!! ARPACK writes this number in single precision. The value must stay the
!! same, so that both codes take the same decisions.

!----------------------------------------------------------------------------
!                                                             GetStartVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Make a starting vector for the factorization
!
! Makes a random vector, or uses the given one.
! It forces the vector into the range of OP, and makes it orthogonal to the
! current basis.
!
! The routine returns whenever it needs a product with OP or B. Call it again
! with the same arguments until `task` is `done`.
!
! This is the ARPACK routine `dgetv0` and `sgetv0`.

INTERFACE GetStartVector
  MODULE SUBROUTINE GetStartVector1(obj, numTry, isGiven, j, v, resid, &
                                    workd, info, task)
    TYPE(ArnoldiBase_), INTENT(INOUT) :: obj
    !! settings and state
    INTEGER(I4B), INTENT(IN) :: numTry
    !! number of this attempt, 1 at first
    !! only the first attempt multiplies the vector by OP
    LOGICAL(LGT), INTENT(IN) :: isGiven
    !! true if `resid` holds a vector to use, false to make a random one
    INTEGER(I4B), INTENT(IN) :: j
    !! the result is orthogonal to the first `j - 1` columns of `v`
    REAL(DFP), CONTIGUOUS, INTENT(IN) :: v(:, :)
    !! basis vectors
    REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: resid(:)
    !! the starting vector
    REAL(DFP), CONTIGUOUS, INTENT(INOUT) :: workd(:, :)
    !! work vectors
    !! when done, the first column holds `B * resid`
    INTEGER(I4B), INTENT(OUT) :: info
    !! 0 on success, -1 if no vector was found
    INTEGER(I4B), INTENT(OUT) :: task
    !! what the caller has to do, see [[ArnoldiTaskOpt_]]
  END SUBROUTINE GetStartVector1
END INTERFACE GetStartVector

!----------------------------------------------------------------------------
!                                                             GetStartVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Make a starting vector for the complex factorization
!
! This is the ARPACK routine `zgetv0` and `cgetv0`.
!
! See also: [[GetStartVector1]]

INTERFACE GetStartVector
  MODULE SUBROUTINE GetStartVector2(obj, numTry, isGiven, j, v, resid, &
                                    workd, info, task)
    TYPE(ArnoldiBase_), INTENT(INOUT) :: obj
    !! settings and state
    INTEGER(I4B), INTENT(IN) :: numTry
    !! number of this attempt, 1 at first
    !! only the first attempt multiplies the vector by OP
    LOGICAL(LGT), INTENT(IN) :: isGiven
    !! true if `resid` holds a vector to use, false to make a random one
    INTEGER(I4B), INTENT(IN) :: j
    !! the result is orthogonal to the first `j - 1` columns of `v`
    COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: v(:, :)
    !! basis vectors
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: resid(:)
    !! the starting vector
    COMPLEX(DFPC), CONTIGUOUS, INTENT(INOUT) :: workd(:, :)
    !! work vectors
    !! when done, the first column holds `B * resid`
    INTEGER(I4B), INTENT(OUT) :: info
    !! 0 on success, -1 if no vector was found
    INTEGER(I4B), INTENT(OUT) :: task
    !! what the caller has to do, see [[ArnoldiTaskOpt_]]
  END SUBROUTINE GetStartVector2
END INTERFACE GetStartVector

!----------------------------------------------------------------------------
!                                                                   GetBNorm
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: B-norm of a real vector
!
! Returns `SQRT(x^T B x)`, or the 2-norm if B is the identity.

INTERFACE GetBNorm
  MODULE FUNCTION GetBNorm1(isGeneralized, x, bx) RESULT(ans)
    LOGICAL(LGT), INTENT(IN) :: isGeneralized
    !! if false, B is the identity and `bx` is not used
    REAL(DFP), CONTIGUOUS, INTENT(IN) :: x(:)
    !! vector
    REAL(DFP), CONTIGUOUS, INTENT(IN) :: bx(:)
    !! `B * x`
    REAL(DFP) :: ans
  END FUNCTION GetBNorm1
END INTERFACE GetBNorm

!----------------------------------------------------------------------------
!                                                                   GetBNorm
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: B-norm of a complex vector
!
! Returns `SQRT(ABS(x^H B x))`, or the 2-norm if B is the identity.

INTERFACE GetBNorm
  MODULE FUNCTION GetBNorm2(isGeneralized, x, bx) RESULT(ans)
    LOGICAL(LGT), INTENT(IN) :: isGeneralized
    !! if false, B is the identity and `bx` is not used
    COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: x(:)
    !! vector
    COMPLEX(DFPC), CONTIGUOUS, INTENT(IN) :: bx(:)
    !! `B * x`
    REAL(DFP) :: ans
  END FUNCTION GetBNorm2
END INTERFACE GetBNorm

!----------------------------------------------------------------------------
!                                                             RequestProduct
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Ask the caller for a product with OP or B
!
! Sets the columns of the operand and the result, and counts the product.

INTERFACE
  MODULE PURE SUBROUTINE RequestProduct(obj, task, ix, iy, newTask)
    TYPE(ArnoldiBase_), INTENT(INOUT) :: obj
    !! settings and state
    INTEGER(I4B), INTENT(IN) :: task
    !! `applyOpInit`, `applyOp` or `applyB` of [[ArnoldiTaskOpt_]]
    INTEGER(I4B), INTENT(IN) :: ix
    !! column of `workd` with the vector to multiply
    INTEGER(I4B), INTENT(IN) :: iy
    !! column of `workd` for the result
    INTEGER(I4B), INTENT(OUT) :: newTask
    !! the same as `task`
  END SUBROUTINE RequestProduct
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 StartClock
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Note the time when the solver returns to the caller

INTERFACE
  MODULE SUBROUTINE StartClock(obj, task)
    TYPE(ArnoldiBase_), INTENT(INOUT) :: obj
    !! settings and state
    INTEGER(I4B), INTENT(IN) :: task
    !! task given to the caller
  END SUBROUTINE StartClock
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  StopClock
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Add the time that the caller used for the last task

INTERFACE
  MODULE SUBROUTINE StopClock(obj)
    TYPE(ArnoldiBase_), INTENT(INOUT) :: obj
    !! settings and state
  END SUBROUTINE StopClock
END INTERFACE

END MODULE ArnoldiBase_Method

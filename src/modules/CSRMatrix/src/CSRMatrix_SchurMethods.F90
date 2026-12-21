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

MODULE CSRMatrix_SchurMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: SchurMatVec
PUBLIC :: SymSchurLargestEigenVal

!----------------------------------------------------------------------------
!                                                     AMatVec@SchurMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-30
! summary: Multiplies the Schur complement matrix with a vector.
!
! Computes `y = S x`, where `S` is the Schur complement matrix.
! The routine never forms `S`. It applies `B`, solves with `A`, and
! applies the transpose of `B`.
!
! If `B` has `n` rows and `m` columns, then `A` must be `n` by `n`.
! The vectors `x` and `y` must have size `m`.
! The routine stops the program if the shapes do not match.
!
! @warning
! Factor `A` before the call, for example with a first call to
! `LinSolve` and `isFactored=.FALSE.`. The routine reuses the factors.
! @endwarning
!
! Formula:
!   $$ y = S x, \quad S = B^{T} A^{-1} B $$
!
! See also: [[csrMat_SchurMatVec]], [[csrMat_AtMatVec]]

INTERFACE
  MODULE SUBROUTINE csrMat_AMatVec(A, B, x, y)
    TYPE(CSRMatrix_), INTENT(INOUT) :: A
    !! square matrix of size `n` by `n`, already factored
    TYPE(CSRMatrix_), INTENT(INOUT) :: B
    !! matrix of size `n` by `m`, it can be rectangular
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = m`
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result `S x`, `SIZE(y) = m`
  END SUBROUTINE csrMat_AMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                    AtMatVec@SchurMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-30
! summary: Multiplies the transpose of the Schur complement with a vector.
!
! Computes `y = S^T x`, where `S` is the Schur complement matrix.
! The routine never forms `S`. It applies `B`, solves with `A` or its
! transpose, and applies the transpose of `B`.
!
! If `B` has `n` rows and `m` columns, then `A` must be `n` by `n`.
! The vectors `x` and `y` must have size `m`.
! The routine stops the program if the shapes do not match.
!
! If `isASym` is true, the solve uses `A` itself, which saves work.
! Otherwise the solve uses the transpose of `A`.
!
! @warning
! Factor `A` before the call, for example with a first call to
! `LinSolve` and `isFactored=.FALSE.`. The routine reuses the factors.
! @endwarning
!
! Formula:
!   $$ y = S^{T} x, \quad S = B^{T} A^{-1} B $$
!
! See also: [[csrMat_SchurMatVec]], [[csrMat_AMatVec]]

INTERFACE
  MODULE SUBROUTINE csrMat_AtMatVec(A, B, x, y, isASym)
    TYPE(CSRMatrix_), INTENT(INOUT) :: A
    !! square matrix of size `n` by `n`, already factored
    TYPE(CSRMatrix_), INTENT(INOUT) :: B
    !! matrix of size `n` by `m`, it can be rectangular
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = m`
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result `S^T x`, `SIZE(y) = m`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isASym
    !! true if `A` is symmetric, default is false
  END SUBROUTINE csrMat_AtMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SchurMatVec@SchurMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-01-30
! summary: Multiplies the Schur complement (or its transpose) with a vector.
!
! Computes `y = S x`, or `y = S^T x` if `isTranspose` is true.
! Here `S` is the Schur complement matrix. The routine never forms `S`.
!
! If `B` has `n` rows and `m` columns, then `A` must be `n` by `n`.
! The vectors `x` and `y` must have size `m`.
!
! @warning
! Factor `A` before the call, for example with a first call to
! `LinSolve` and `isFactored=.FALSE.`. The routine reuses the factors.
! @endwarning
!
! Formula:
!   $$ S = B^{T} A^{-1} B $$
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SchurMatVec_test_1.F90)
!
! See also: [[csrMat_AMatVec]], [[csrMat_AtMatVec]]

INTERFACE
  MODULE SUBROUTINE csrMat_SchurMatVec(A, B, x, y, isTranspose, isASym)
    TYPE(CSRMatrix_), INTENT(INOUT) :: A
    !! square matrix of size `n` by `n`, already factored
    TYPE(CSRMatrix_), INTENT(INOUT) :: B
    !! matrix of size `n` by `m`, it can be rectangular
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = m`
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result, `SIZE(y) = m`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, computes `S^T x` instead of `S x`, default is false
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isASym
    !! true if `A` is symmetric, default is false.
    !! It matters only when `isTranspose` is true.
  END SUBROUTINE csrMat_SchurMatVec
END INTERFACE

INTERFACE SchurMatVec
  MODULE PROCEDURE csrMat_SchurMatVec
END INTERFACE SchurMatVec

!----------------------------------------------------------------------------
!                                                   SymSchurLargestEigenVal1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-10
! summary: Returns the largest eigenvalue of the Schur complement.
!
! Computes the largest eigenvalue of `S = B^T A^{-1} B`, where `A` is
! symmetric. The routine never forms `S`. It uses the Lanczos method of
! [[SymLanczos_Method]], which needs only products of `S` with a vector.
!
! Let `n` be the number of columns of `B`. The eigenproblem has size `n`.
! The solver needs `n >= 2` and `1 < NCV <= n`.
!
! If the sizes are not valid, the routine prints a message to `stderr`
! and returns 0. It does not start the solver.
! If the Lanczos method fails, the routine prints a message to `stderr`
! and returns 0.
! If it stops after `maxIter` iterations, the routine prints a warning.
! It returns the eigenvalue if it has converged, and 0 otherwise.
!
! The result 0 can also be a true eigenvalue. Pass `info` to tell the
! two cases apart.
!
! @warning
! Factor `A` before the call, for example with a first call to
! `LinSolve` and `isFactored=.FALSE.`. The routine reuses the factors.
! @endwarning
!
! Formula:
!   $$ S = B^{T} A^{-1} B $$
!
! Changes:
!
! - 2026-12-08: After a failure of `dsaupd`, the routine returns 0 and
!   skips `dseupd`. Before, it called `dseupd` and could return an
!   unconverged value. Reaching `maxIter` is now a warning.
! - 2026-12-08: New optional argument `info`. The routine checks `n`
!   and `NCV` before it calls ARPACK.
! - 2026-12-22: The routine uses [[SymLanczos_Method]] instead of ARPACK.
! - The routine calls [[SymSchurLargestEigenVal2]] with `nev = 1`
!   instead of a copy of its code. The results, defaults and `info` do
!   not change; error messages name `SymSchurLargestEigenVal2`
!   (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymSchurLargestEigenVal_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/SymSchurLargestEigenVal_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/SymSchurLargestEigenVal_test_3.F90)
!
! See also: [[SymSchurLargestEigenVal2]], [[csrMat_SchurMatVec]]

INTERFACE
  MODULE FUNCTION SymSchurLargestEigenVal1(A, B, which, NCV, maxIter, &
    & tol, info) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(INOUT) :: A
    !! symmetric square matrix, already factored
    TYPE(CSRMatrix_), INTENT(INOUT) :: B
    !! matrix with `n` columns, it can be rectangular
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "LM"` selects the eigenvalue of largest absolute value.
    !! `which = "LA"` selects the algebraically largest eigenvalue.
    !! Default is `"LA"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! number of Lanczos vectors, it must be greater than 1
    !! and not larger than `n`. Default is `MIN(n, 20)`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations, default is `10 * n`
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! relative tolerance, default is 0.0, which means machine precision
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, 1 if the eigenvalue did not converge in `maxIter`
    !! iterations. A negative value is an error. It is -1 if `n < 1`,
    !! -2 if `n < 2` and -3 if `NCV` is not valid. Other negative values
    !! are error codes of [[SymLanczos_Method]].
    REAL(DFP) :: ans
    !! the selected eigenvalue, or 0 if `info` is not 0
  END FUNCTION SymSchurLargestEigenVal1
END INTERFACE

INTERFACE SymSchurLargestEigenVal
  MODULE PROCEDURE SymSchurLargestEigenVal1
END INTERFACE SymSchurLargestEigenVal

!----------------------------------------------------------------------------
!                                                 SymSchurLargestEigenVal2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-30
! summary: Returns several largest eigenvalues of the Schur complement.
!
! Computes `nev` eigenvalues of `S = B^T A^{-1} B`, where `A` is symmetric.
! The routine never forms `S`. It uses the Lanczos method of
! [[SymLanczos_Method]], which needs only products of `S` with a vector.
!
! Let `n` be the number of columns of `B`. The eigenproblem has size `n`.
! The `which` argument selects the end of the spectrum.
! The solver needs `0 < nev < n` and `nev < NCV <= n`.
!
! If the sizes are not valid, the routine prints a message to `stderr`
! and returns zeros. It does not start the solver.
! If the Lanczos method fails, the routine prints a message to `stderr`
! and sets all returned values to 0.
! If it stops after `maxIter` iterations, the routine prints a warning.
! It returns the converged eigenvalues first and sets the others to 0.
!
! The value 0 can also be a true eigenvalue. Pass `info` to tell the
! two cases apart.
!
! @warning
! Factor `A` before the call, for example with a first call to
! `LinSolve` and `isFactored=.FALSE.`. The routine reuses the factors.
! @endwarning
!
! Formula:
!   $$ S = B^{T} A^{-1} B $$
!
! Changes:
!
! - 2026-12-08: After a failure of `dsaupd`, the routine returns zeros
!   and skips `dseupd`. Before, `dseupd` overwrote the zeros. Reaching
!   `maxIter` is now a warning.
! - 2026-12-08: New optional argument `info`. The routine checks `n`,
!   `nev` and `NCV` before it calls ARPACK.
! - 2026-12-22: The routine uses [[SymLanczos_Method]] instead of ARPACK.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymSchurLargestEigenVal_test_1.F90)
!   with `nev = 2`
! - [test 2](|base|CSRMatrix/examples/SymSchurLargestEigenVal_test_2.F90)
!   with `nev = 2`
! - [test 3](|base|CSRMatrix/examples/SymSchurLargestEigenVal_test_3.F90)
!   with `nev = 5`
!
! See also: [[SymSchurLargestEigenVal1]]

INTERFACE
  MODULE FUNCTION SymSchurLargestEigenVal2(A, B, nev, which, NCV, &
      & maxIter, tol, info) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(INOUT) :: A
    !! symmetric square matrix, already factored
    TYPE(CSRMatrix_), INTENT(INOUT) :: B
    !! matrix with `n` columns, it can be rectangular
    INTEGER(I4B), INTENT(IN) :: nev
    !! number of eigenvalues requested, `nev < n`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "LM"` selects the eigenvalues of largest absolute value.
    !! `which = "LA"` selects the algebraically largest eigenvalues.
    !! Default is `"LA"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! number of Lanczos vectors, it must be greater than `nev`
    !! and not larger than `n`.
    !! Default is `MIN(n, MAX(2*nev+1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations, default is `10 * n`
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! relative tolerance, default is 0.0, which means machine precision
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that did
    !! not converge in `maxIter` iterations. A negative value is an error. It
    !! is -1 if `n < 1`, -2 if `nev` is not in `1, ..., n-1` and -3 if `NCV`
    !! is not valid. Other negative values are error codes of
    !! [[SymLanczos_Method]].
    REAL(DFP) :: ans(nev)
    !! the selected eigenvalues; 0 for each value that did not converge
  END FUNCTION SymSchurLargestEigenVal2
END INTERFACE

INTERFACE SymSchurLargestEigenVal
  MODULE PROCEDURE SymSchurLargestEigenVal2
END INTERFACE SymSchurLargestEigenVal

END MODULE CSRMatrix_SchurMethods

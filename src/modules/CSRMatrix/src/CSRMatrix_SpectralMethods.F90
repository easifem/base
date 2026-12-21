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

MODULE CSRMatrix_SpectralMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SymLargestEigenval
PUBLIC :: SymSmallestEigenval
PUBLIC :: SymLargestEigen
PUBLIC :: SymSmallestEigen

!----------------------------------------------------------------------------
!                                                       SymLargestEigenval
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-10
! summary: Returns the largest eigenvalue of a real symmetric CSR matrix
!
! This function returns the largest eigenvalue of the symmetric matrix
! `mat`. It uses the ARPACK Lanczos method for symmetric problems.
!
! The matrix is only multiplied with vectors. It is not changed.
!
! ARPACK needs `SIZE(mat, 1) >= 2` and `1 < NCV <= SIZE(mat, 1)`.
! Otherwise the function prints an error to `stderr` and returns zero.
! It does not call ARPACK.
!
! If ARPACK reports an error, the function prints the message to
! `stderr` and returns zero. If ARPACK stops after `maxIter`
! iterations, the function prints a warning. It returns the eigenvalue
! if it has converged, and zero otherwise. The function never stops
! the program.
!
! The result zero can also be a true eigenvalue. Pass `info` to tell
! the two cases apart.
!
! @note
! The matrix must be symmetric. This is not checked.
! @endnote
!
! @note
! This function needs ARPACK (build option `USE_ARPACK`). Without it,
! the function prints an error to `stderr`, returns zero and sets
! `info = -200`.
! @endnote
!
! Changes:
!
! - 2026-12-08: base builds without ARPACK. Then the function returns
!   zero with `info = -200`. Before, the build failed.
! - 2026-12-08: The function checks the sizes before it calls ARPACK.
! - 2026-12-08: New optional argument `info`. Messages go to `stderr`.
!   After an error in `dsaupd`, the function skips `dseupd`. Reaching
!   `maxIter` is a warning.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymLargestEigenVal_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/SymLargestEigenVal_test_2.F90)
!   checks `info`
!
! See also: [[SymLargestEigenVal2]], [[SymSmallestEigenVal1]]

INTERFACE
  MODULE FUNCTION SymLargestEigenVal1(mat, which, NCV, maxIter, tol, &
                                      info) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "LM"` finds the eigenvalue of largest magnitude.
    !! `which = "LA"` finds the algebraically largest eigenvalue.
    !! Default is `"LA"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than 1 and at most `SIZE(mat, 1)`.
    !! Default is `MIN(n, 20)`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalue.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, 1 if the eigenvalue did not converge in `maxIter`
    !! iterations. A negative value is an error. It is -1 if `n < 1`,
    !! -2 if `n < 2`, -3 if `NCV` is not valid and -200 if base is built
    !! without ARPACK. Other negative values are error codes of ARPACK
    !! `dsaupd` or `dseupd`.
    REAL(DFP) :: ans
    !! the eigenvalue selected by `which`, or 0 if `info` is not 0
  END FUNCTION SymLargestEigenVal1
END INTERFACE

INTERFACE SymLargestEigenVal
  MODULE PROCEDURE SymLargestEigenVal1
END INTERFACE SymLargestEigenVal

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-10
! summary: Returns the `nev` largest eigenvalues of a symmetric CSR matrix
!
! This function returns `nev` eigenvalues of the symmetric matrix `mat`.
! It selects them from the large end of the spectrum, as set by `which`.
! It uses the ARPACK Lanczos method for symmetric problems.
!
! The matrix is only multiplied with vectors. It is not changed.
!
! If ARPACK reports an error, the function prints the message to
! `stderr` and returns zeros. If ARPACK stops after `maxIter`
! iterations, the function prints a warning. It returns the converged
! eigenvalues first and sets the others to zero. The function never
! stops the program.
!
! The value zero can also be a true eigenvalue. Pass `info` to tell
! the two cases apart.
!
! @note
! The matrix must be symmetric. This is not checked.
! @endnote
!
! @note
! ARPACK needs `0 < nev < SIZE(mat, 1)` and
! `nev < NCV <= SIZE(mat, 1)`. Otherwise the function prints an error
! to `stderr` and returns zeros. The order of the returned values is the
! one given by ARPACK. Do not rely on it.
! @endnote
!
! @note
! This function needs ARPACK (build option `USE_ARPACK`). Without it,
! the function prints an error to `stderr`, returns zeros and sets
! `info = -200`.
! @endnote
!
! Changes:
!
! - 2026-12-08: base builds without ARPACK. Then the function returns
!   zeros with `info = -200`. Before, the build failed.
! - 2026-12-08: The function checks the sizes before it calls ARPACK.
! - 2026-12-08: New optional argument `info`. Messages go to `stderr`.
!   After an error in `dsaupd`, the function skips `dseupd`. Reaching
!   `maxIter` is a warning.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymLargestEigenVal_test_1.F90)
!   includes `nev = 3` and user given `NCV`, `maxIter` and `tol`
! - [test 2](|base|CSRMatrix/examples/SymLargestEigenVal_test_2.F90)
!   checks `info`
!
! See also: [[SymLargestEigenVal1]], [[SymSmallestEigenVal2]]

INTERFACE
  MODULE FUNCTION SymLargestEigenVal2(mat, nev, which, NCV, maxIter, tol, &
                                      info) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    INTEGER(I4B), INTENT(IN) :: nev
    !! number of eigenvalues requested
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "LM"` finds the eigenvalues of largest magnitude.
    !! `which = "LA"` finds the algebraically largest eigenvalues.
    !! Default is `"LA"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than `nev` and at most `SIZE(mat, 1)`.
    !! Default is `MIN(n, MAX(2 * nev + 1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalues.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that
    !! did not converge in `maxIter` iterations. A negative value is an
    !! error. It is -1 if `n < 1`, -2 if `nev` is not in `1, ..., n-1`,
    !! -3 if `NCV` is not valid and -200 if base is built without
    !! ARPACK. Other negative values are error codes of ARPACK `dsaupd`
    !! or `dseupd`.
    REAL(DFP) :: ans(nev)
    !! the `nev` eigenvalues selected by `which`; 0 for each value that
    !! did not converge
  END FUNCTION SymLargestEigenVal2
END INTERFACE

INTERFACE SymLargestEigenVal
  MODULE PROCEDURE SymLargestEigenVal2
END INTERFACE SymLargestEigenVal

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-10
! summary: Returns the smallest eigenvalue of a real symmetric CSR matrix
!
! This function returns the smallest eigenvalue of the symmetric matrix
! `mat`. It uses the ARPACK Lanczos method with the shift-invert mode.
! ARPACK finds large eigenvalues best, so the function works on the
! inverse of `mat`.
!
! Each Lanczos step solves a linear system with `mat`. The first solve
! factors the current values of `mat` with SuperLU. The next solves
! reuse these factors.
!
! ARPACK needs `SIZE(mat, 1) >= 2` and `1 < NCV <= SIZE(mat, 1)`.
! Otherwise the function prints an error to `stderr` and returns zero.
! It does not call ARPACK.
!
! `which` must be `"SA"` or `"SM"`, in upper or lower case. Otherwise
! the function prints an error to `stderr` and returns zero.
!
! If ARPACK or a linear solve reports an error, the function prints the
! message to `stderr` and returns zero. If ARPACK stops after `maxIter`
! iterations, the function prints a warning. It returns the eigenvalue
! if it has converged, and zero otherwise. The function never stops
! the program.
!
! The result zero is not an eigenvalue of a nonsingular `mat`. Pass
! `info` to get the reason of a failure.
!
! @note
! The matrix must be symmetric and nonsingular. This is not checked.
! @endnote
!
! @warning
! `"SA"` does not have the ARPACK meaning. If `mat` is indefinite,
! `"SA"` gives the smallest positive eigenvalue, not the algebraically
! smallest (negative) one. `"SM"` gives the eigenvalue closest to zero.
! Use [[SymSmallestEigen1]] with a shift below the smallest eigenvalue
! to get the negative one.
! @endwarning
!
! @note
! This function needs ARPACK and SuperLU (build options `USE_ARPACK`
! and `USE_SuperLU`). Without ARPACK, the function prints an error to
! `stderr` and sets `info = -200`. Without SuperLU, it does the same
! with `info = -201`. The SuperLU factors stay stored in `mat` after
! the call. Factors from an earlier LinSolve are not used, because the
! values of `mat` may have changed since then.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymSmallestEigenVal_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/SymSmallestEigenVal_test_2.F90)
!   changes the values of `mat` after LinSolve
! - [test 4](|base|CSRMatrix/examples/SymSmallestEigenVal_test_4.F90)
!   with valid and invalid `which` and an indefinite `mat`
! - [test 5](|base|CSRMatrix/examples/SymSmallestEigenVal_test_5.F90)
!   checks `info`
!
! Changes:
!
! - 2026-12-08: base builds without ARPACK. Then the function returns
!   zero with `info = -200`. Before, the build failed.
! - 2026-12-08: The function checks the sizes before it calls ARPACK.
!   It accepts only `which = "SA"` or `"SM"`. Before, any `which` was
!   used, and `"LA"` gave the same result as `"SA"`.
! - 2026-12-08: New optional argument `info`. Messages go to `stderr`.
!   An error in `dseupd` or in a linear solve no longer stops the
!   program. Reaching `maxIter` is a warning.
!
! See also: [[SymSmallestEigenVal2]], [[SymLargestEigenVal1]]

INTERFACE
  MODULE FUNCTION SymSmallestEigenVal1(mat, which, NCV, maxIter, tol, &
                                       info) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "SM"` finds the eigenvalue closest to zero.
    !! `which = "SA"` finds the smallest positive eigenvalue.
    !! Default is `"SA"`. Both are the smallest one if `mat` is
    !! positive definite. Other values are not valid.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than 1 and at most `SIZE(mat, 1)`.
    !! Default is `MIN(n, 20)`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalue.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success, 1 if the eigenvalue did not converge in `maxIter`
    !! iterations. A negative value is an error. It is -1 if `n < 1`,
    !! -2 if `n < 2`, -3 if `NCV` is not valid, -5 if `which` is not
    !! valid, -100 if a linear solve fails, -200 if base is built
    !! without ARPACK and -201 if it is built without SuperLU. Other
    !! negative values are error codes of ARPACK `dsaupd` or `dseupd`.
    REAL(DFP) :: ans
    !! the eigenvalue selected by `which`, or 0 if `info` is not 0
  END FUNCTION SymSmallestEigenVal1
END INTERFACE

INTERFACE SymSmallestEigenVal
  MODULE PROCEDURE SymSmallestEigenVal1
END INTERFACE SymSmallestEigenVal

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-10
! summary: Returns the `nev` smallest eigenvalues of a symmetric CSR matrix
!
! This function returns `nev` eigenvalues of the symmetric matrix `mat`.
! It selects them from the small end of the spectrum, as set by `which`.
! It uses the ARPACK Lanczos method with the shift-invert mode.
!
! Each Lanczos step solves a linear system with `mat`. The first solve
! factors the current values of `mat` with SuperLU. The next solves
! reuse these factors.
!
! ARPACK needs `0 < nev < SIZE(mat, 1)` and
! `nev < NCV <= SIZE(mat, 1)`. Otherwise the function prints an error
! to `stderr` and returns zeros. It does not call ARPACK.
!
! `which` must be `"SA"` or `"SM"`, in upper or lower case. Otherwise
! the function prints an error to `stderr` and returns zeros.
!
! If ARPACK or a linear solve reports an error, the function prints the
! message to `stderr` and returns zeros. If ARPACK stops after
! `maxIter` iterations, the function prints a warning. It returns the
! converged eigenvalues first and sets the others to zero. The function
! never stops the program. Pass `info` to get the reason of a failure.
!
! @note
! The matrix must be symmetric and nonsingular. This is not checked.
! @endnote
!
! @warning
! `"SA"` does not have the ARPACK meaning. If `mat` is indefinite,
! `"SA"` gives the smallest positive eigenvalues, not the
! algebraically smallest (negative) ones. `"SM"` gives the eigenvalues
! closest to zero.
! @endwarning
!
! @note
! This function needs ARPACK and SuperLU (build options `USE_ARPACK`
! and `USE_SuperLU`). Without ARPACK, the function prints an error to
! `stderr` and sets `info = -200`. Without SuperLU, it does the same
! with `info = -201`. The SuperLU factors stay stored in `mat` after
! the call. Factors from an earlier LinSolve are not used, because the
! values of `mat` may have changed since then.
! @endnote
!
! Changes:
!
! - 2026-12-08: base builds without ARPACK. Then the function returns
!   zeros with `info = -200`. Before, the build failed.
! - 2026-12-08: The default `NCV` is `MIN(n, MAX(2 * nev + 1, 20))`.
!   Before, it was `MIN(n, 20)`, and `nev >= 20` stopped the program.
!   The function checks the sizes before it calls ARPACK.
!   It accepts only `which = "SA"` or `"SM"`. Before, any `which` was
!   used, and `"LA"` gave the same result as `"SA"`.
! - 2026-12-08: New optional argument `info`. Messages go to `stderr`.
!   An error in `dsaupd` or in a linear solve no longer stops the
!   program. Reaching `maxIter` is a warning.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymSmallestEigenVal_test_1.F90)
!   includes `nev = 3` and user given `NCV`, `maxIter` and `tol`
! - [test 2](|base|CSRMatrix/examples/SymSmallestEigenVal_test_2.F90)
!   changes the values of `mat` after LinSolve
! - [test 3](|base|CSRMatrix/examples/SymSmallestEigenVal_test_3.F90)
!   with `nev = 25` and the default `NCV`
! - [test 4](|base|CSRMatrix/examples/SymSmallestEigenVal_test_4.F90)
!   with valid and invalid `which` and an indefinite `mat`
! - [test 5](|base|CSRMatrix/examples/SymSmallestEigenVal_test_5.F90)
!   checks `info`
!
! See also: [[SymSmallestEigenVal1]], [[SymLargestEigenVal2]]

INTERFACE
  MODULE FUNCTION SymSmallestEigenVal2(mat, nev, which, &
    & NCV, maxIter, tol, info) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    INTEGER(I4B), INTENT(IN) :: nev
    !! number of eigenvalues requested
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "SM"` finds the eigenvalues closest to zero.
    !! `which = "SA"` finds the smallest positive eigenvalues.
    !! Default is `"SA"`. Both are the smallest ones if `mat` is
    !! positive definite. Other values are not valid.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than `nev` and at most `SIZE(mat, 1)`.
    !! Default is `MIN(n, MAX(2 * nev + 1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalues.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that
    !! did not converge in `maxIter` iterations. A negative value is an
    !! error. It is -1 if `n < 1`, -2 if `nev` is not in `1, ..., n-1`,
    !! -3 if `NCV` is not valid, -5 if `which` is not valid, -100 if a
    !! linear solve fails, -200 if base is built without ARPACK and -201
    !! if it is built without SuperLU. Other negative values are error
    !! codes of ARPACK `dsaupd` or `dseupd`.
    REAL(DFP) :: ans(nev)
    !! the `nev` eigenvalues selected by `which`; 0 for each value that
    !! did not converge
  END FUNCTION SymSmallestEigenVal2
END INTERFACE

INTERFACE SymSmallestEigenVal
  MODULE PROCEDURE SymSmallestEigenVal2
END INTERFACE SymSmallestEigenVal

!----------------------------------------------------------------------------
!                                                             SymLargestEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Largest eigenvalues and eigenvectors of a symmetric matrix
!
! Finds eigenvalues and eigenvectors of the symmetric matrix `mat`.
!
! The size of `eigenVal` is the number of eigenvalues. It must be less
! than `SIZE(mat, 1)`.
!
! The routine uses the ARPACK Lanczos method. It only multiplies `mat`
! with vectors.
!
! The eigenvalues come in increasing order. If `info` is positive, only
! the first `SIZE(eigenVal) - info` pairs converged. The others are 0.
! After an error, all of them are 0. The routine prints a message to
! `stderr` and never stops the program.
!
! The eigenvectors have length 1, and they are orthogonal to each other.
! Their sign is arbitrary.
!
! @note
! `mat` must be symmetric. This is not
! checked.
! @endnote
!
! @note
! This routine needs ARPACK (build option `USE_ARPACK`).
! @endnote
!
! Formula:
!   $$ A x = \lambda x $$
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymLargestEigen_test_1.F90)
!
! See also: [[SymLargestEigen2]], [[SymSmallestEigen1]]

INTERFACE SymLargestEigen
  MODULE SUBROUTINE SymLargestEigen1( &
    mat, eigenVal, eigenVec, which, NCV, maxIter, tol, &
    info)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    REAL(DFP), INTENT(OUT) :: eigenVal(:)
    !! eigenvalues in increasing order
    REAL(DFP), OPTIONAL, INTENT(OUT) :: eigenVec(:, :)
    !! eigenvectors, column `i` belongs to `eigenVal(i)`
    !! The shape is `(n, SIZE(eigenVal))`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "LA"` finds the algebraically largest eigenvalues.
    !! `which = "LM"` finds the eigenvalues of largest magnitude.
    !! Default is `"LA"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than `SIZE(eigenVal)` and at most n.
    !! Default is `MIN(n, MAX(2 * SIZE(eigenVal) + 1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalues.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that
    !! did not converge in `maxIter` iterations. A negative value is an
    !! error. It is -1 if `n < 1`, -2 if `SIZE(eigenVal)` is not in
    !! `1, ..., n-1` and -3 if `NCV` is not valid. It is -300 if the
    !! shapes of the arguments do not match. It is -200 if base is built
    !! without ARPACK.
    !! Other negative values are error codes of ARPACK `dsaupd` or
    !! `dseupd`.
  END SUBROUTINE SymLargestEigen1
END INTERFACE SymLargestEigen

!----------------------------------------------------------------------------
!                                                             SymLargestEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Largest eigenvalues and eigenvectors of a generalized problem
!
! Finds eigenvalues and eigenvectors of the generalized problem with the
! matrices `mat` ($K$) and `massMat` ($M$). In dynamics, the eigenvalues
! are the squares of the natural frequencies, and the eigenvectors are
! the mode shapes.
!
! The size of `eigenVal` is the number of eigenvalues. It must be less
! than `SIZE(mat, 1)`.
!
! The routine uses the ARPACK Lanczos method in mode 2. Each step
! multiplies with `mat` and solves a linear system with `massMat`.
!
! The eigenvalues come in increasing order. If `info` is positive, only
! the first `SIZE(eigenVal) - info` pairs converged. The others are 0.
! After an error, all of them are 0. The routine prints a message to
! `stderr` and never stops the program.
!
! The eigenvectors satisfy `x^T M x = 1`, and they are orthogonal with
! respect to `massMat`. Their sign is arbitrary.
!
! @note
! `mat` must be symmetric. `massMat` must be symmetric and positive
! definite. They can have different sparsity patterns.
! This is not checked.
! @endnote
!
! @note
! This routine needs ARPACK and SuperLU (build options `USE_ARPACK` and
! `USE_SuperLU`).
! @endnote
!
! Formula:
!   $$ K x = \lambda M x $$
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SymLargestEigen_test_2.F90)
!
! See also: [[SymLargestEigen1]], [[SymSmallestEigen2]]

INTERFACE SymLargestEigen
  MODULE SUBROUTINE SymLargestEigen2( &
    mat, massMat, eigenVal, eigenVec, which, NCV, maxIter, tol, &
    info)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    TYPE(CSRMatrix_), INTENT(INOUT) :: massMat
    !! second matrix of the problem, size n by n
    REAL(DFP), INTENT(OUT) :: eigenVal(:)
    !! eigenvalues in increasing order
    REAL(DFP), OPTIONAL, INTENT(OUT) :: eigenVec(:, :)
    !! eigenvectors, column `i` belongs to `eigenVal(i)`
    !! The shape is `(n, SIZE(eigenVal))`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "LA"` finds the algebraically largest eigenvalues.
    !! `which = "LM"` finds the eigenvalues of largest magnitude.
    !! Default is `"LA"`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than `SIZE(eigenVal)` and at most n.
    !! Default is `MIN(n, MAX(2 * SIZE(eigenVal) + 1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalues.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that
    !! did not converge in `maxIter` iterations. A negative value is an
    !! error. It is -1 if `n < 1`, -2 if `SIZE(eigenVal)` is not in
    !! `1, ..., n-1` and -3 if `NCV` is not valid. It is -300 if the
    !! shapes of the arguments do not match. It is -200 if base is built
    !! without ARPACK.
    !! It is -100 if a linear solve fails and -201 if base is built
    !! without SuperLU.
    !! Other negative values are error codes of ARPACK `dsaupd` or
    !! `dseupd`.
  END SUBROUTINE SymLargestEigen2
END INTERFACE SymLargestEigen

!----------------------------------------------------------------------------
!                                                            SymSmallestEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Smallest eigenvalues and eigenvectors of a symmetric matrix
!
! Finds eigenvalues and eigenvectors of the symmetric matrix `mat`.
!
! The size of `eigenVal` is the number of eigenvalues. It must be less
! than `SIZE(mat, 1)`.
!
! The routine uses the ARPACK Lanczos method in shift-invert mode. It
! finds the eigenvalues near the shift `sigma`. For the smallest
! eigenvalues, `sigma` must be below them. The default 0 is right if `mat`
! is positive definite. If `mat` is singular, as for a body
! without supports, use a small negative `sigma`. If `mat` has negative
! eigenvalues, use a `sigma` below them.
!
! The eigenvalues come in increasing order. If `info` is positive, only
! the first `SIZE(eigenVal) - info` pairs converged. The others are 0.
! After an error, all of them are 0. The routine prints a message to
! `stderr` and never stops the program.
!
! The eigenvectors have length 1, and they are orthogonal to each other.
! Their sign is arbitrary.
!
! @note
! `mat` must be symmetric. This is not
! checked.
! @endnote
!
! @note
! `mat - sigma * I` must not be singular, so `sigma` must not be an
! eigenvalue.
! @endnote
!
! @note
! This routine needs ARPACK and SuperLU (build options `USE_ARPACK` and
! `USE_SuperLU`).
! @endnote
!
! Formula:
!   $$ A x = \lambda x $$
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SymSmallestEigen_test_1.F90)
!
! See also: [[SymSmallestEigen2]], [[SymLargestEigen1]]

INTERFACE SymSmallestEigen
  MODULE SUBROUTINE SymSmallestEigen1( &
    mat, eigenVal, eigenVec, which, sigma, NCV, maxIter, tol, &
    info)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    REAL(DFP), INTENT(OUT) :: eigenVal(:)
    !! eigenvalues in increasing order
    REAL(DFP), OPTIONAL, INTENT(OUT) :: eigenVec(:, :)
    !! eigenvectors, column `i` belongs to `eigenVal(i)`
    !! The shape is `(n, SIZE(eigenVal))`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "SA"` finds the smallest eigenvalues above `sigma`.
    !! If there are too few above `sigma`, the lowest ones below it fill
    !! the rest.
    !! `which = "SM"` finds the eigenvalues closest to `sigma`.
    !! Default is `"SA"`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: sigma
    !! shift, default is 0.0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than `SIZE(eigenVal)` and at most n.
    !! Default is `MIN(n, MAX(2 * SIZE(eigenVal) + 1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalues.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that
    !! did not converge in `maxIter` iterations. A negative value is an
    !! error. It is -1 if `n < 1`, -2 if `SIZE(eigenVal)` is not in
    !! `1, ..., n-1` and -3 if `NCV` is not valid. It is -300 if the
    !! shapes of the arguments do not match. It is -200 if base is built
    !! without ARPACK.
    !! It is -5 if `which` is not valid.
    !! It is -100 if a linear solve fails and -201 if base is built
    !! without SuperLU.
    !! Other negative values are error codes of ARPACK `dsaupd` or
    !! `dseupd`.
  END SUBROUTINE SymSmallestEigen1
END INTERFACE SymSmallestEigen

!----------------------------------------------------------------------------
!                                                            SymSmallestEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Smallest eigenvalues and eigenvectors of a generalized problem
!
! Finds eigenvalues and eigenvectors of the generalized problem with the
! matrices `mat` ($K$) and `massMat` ($M$). In dynamics, the eigenvalues
! are the squares of the natural frequencies, and the eigenvectors are
! the mode shapes.
!
! The size of `eigenVal` is the number of eigenvalues. It must be less
! than `SIZE(mat, 1)`.
!
! The routine uses the ARPACK Lanczos method in shift-invert mode. It
! finds the eigenvalues near the shift `sigma`. For the smallest
! eigenvalues, `sigma` must be below them. The default 0 is right if `mat`
! is positive definite. If `mat` is singular, as for a body
! without supports, use a small negative `sigma`. If `mat` has negative
! eigenvalues, use a `sigma` below them.
!
! The eigenvalues come in increasing order. If `info` is positive, only
! the first `SIZE(eigenVal) - info` pairs converged. The others are 0.
! After an error, all of them are 0. The routine prints a message to
! `stderr` and never stops the program.
!
! The eigenvectors satisfy `x^T M x = 1`, and they are orthogonal with
! respect to `massMat`. Their sign is arbitrary.
!
! @note
! `mat` must be symmetric. `massMat` must be symmetric and positive
! semidefinite. They can have different sparsity patterns.
! This is not checked.
! @endnote
!
! @note
! `mat - sigma * massMat` must not be singular, so `sigma` must not be an
! eigenvalue.
! @endnote
!
! @note
! This routine needs ARPACK and SuperLU (build options `USE_ARPACK` and
! `USE_SuperLU`).
! @endnote
!
! Formula:
!   $$ K x = \lambda M x $$
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SymSmallestEigen_test_2.F90)
!
! See also: [[SymSmallestEigen1]], [[SymLargestEigen2]]

INTERFACE SymSmallestEigen
  MODULE SUBROUTINE SymSmallestEigen2( &
    mat, massMat, eigenVal, eigenVec, which, sigma, NCV, maxIter, tol, &
    info)
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! real symmetric sparse matrix of size n by n
    TYPE(CSRMatrix_), INTENT(INOUT) :: massMat
    !! second matrix of the problem, size n by n
    REAL(DFP), INTENT(OUT) :: eigenVal(:)
    !! eigenvalues in increasing order
    REAL(DFP), OPTIONAL, INTENT(OUT) :: eigenVec(:, :)
    !! eigenvectors, column `i` belongs to `eigenVal(i)`
    !! The shape is `(n, SIZE(eigenVal))`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: which
    !! `which = "SA"` finds the smallest eigenvalues above `sigma`.
    !! If there are too few above `sigma`, the lowest ones below it fill
    !! the rest.
    !! `which = "SM"` finds the eigenvalues closest to `sigma`.
    !! Default is `"SA"`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: sigma
    !! shift, default is 0.0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: NCV
    !! Number of Lanczos vectors generated.
    !! It must be greater than `SIZE(eigenVal)` and at most n.
    !! Default is `MIN(n, MAX(2 * SIZE(eigenVal) + 1, 20))`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum number of iterations. Default is `10 * n`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Relative accuracy of the eigenvalues.
    !! Default is 0.0, which lets ARPACK use the machine precision.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 on success. A positive value is the number of eigenvalues that
    !! did not converge in `maxIter` iterations. A negative value is an
    !! error. It is -1 if `n < 1`, -2 if `SIZE(eigenVal)` is not in
    !! `1, ..., n-1` and -3 if `NCV` is not valid. It is -300 if the
    !! shapes of the arguments do not match. It is -200 if base is built
    !! without ARPACK.
    !! It is -5 if `which` is not valid.
    !! It is -100 if a linear solve fails and -201 if base is built
    !! without SuperLU.
    !! Other negative values are error codes of ARPACK `dsaupd` or
    !! `dseupd`.
  END SUBROUTINE SymSmallestEigen2
END INTERFACE SymSmallestEigen

END MODULE CSRMatrix_SpectralMethods

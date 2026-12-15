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

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-06
! summary: Eigenvalues and eigenvectors of symmetric matrices.
!
! This module computes the eigenvalues and eigenvectors of real symmetric
! matrices.
!
! - [[SymEigenValues2by2]] and [[SymEigenValues3by3]] return the
!   eigenvalues of 2 by 2 and 3 by 3 matrices in closed form.
! - [[SymEigenValuesUpto3]] handles matrices of size 1, 2 and 3.
! - [[SymEigenValues]] is a function for a matrix of any size.
! - [[GetSymEigenValues]] and [[GetSymEigenValues_]] are the subroutine
!   forms of `SymEigenValues`. The second one may overwrite the matrix.
! - [[GetSymEigenJacobi]] returns eigenvalues and eigenvectors by the
!   Jacobi method.
!
! The closed form routines and `GetSymEigenJacobi` read only the diagonal
! and the upper triangle of the matrix. No routine checks the symmetry.
!
! For a matrix of size 4 or more, `SymEigenValues`, `GetSymEigenValues`
! and `GetSymEigenValues_` call `SYEV` of Lapack95. In a build without
! `USE_LAPACK95`, they use `GetSymEigenJacobi`, which is slower for large
! matrices.
!
! The routines without eigenvectors return the eigenvalues in increasing
! order. `GetSymEigenJacobi` returns them in decreasing order.

MODULE EigenUtility
USE GlobalData, ONLY: DFP, I4B, LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: SymEigenValues2by2
PUBLIC :: SymEigenValues3by3
PUBLIC :: SymEigenValuesUpto3
PUBLIC :: SymEigenValues
PUBLIC :: GetSymEigenValues
PUBLIC :: GetSymEigenValues_
PUBLIC :: GetSymEigenJacobi

!----------------------------------------------------------------------------
!                                                                 SymEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Eigenvalues of a 2 by 2 symmetric matrix.
!
! Returns the two eigenvalues of a symmetric 2 by 2 matrix in increasing
! order. It uses a closed form.
!
! The routine reads only `mat(1, 1)`, `mat(1, 2)` and `mat(2, 2)`.
!
! Changes:
!   - 2026-12-12: Very small and very large entries do not underflow or
!     overflow.
!
! Returns:
!   ans : REAL(DFP), shape (2) - eigenvalues in increasing order
!
! Formula:
!   $$\lambda_{1,2} = \frac{a_{11} + a_{22}}{2}
!   \mp \frac{1}{2}\sqrt{(a_{11} - a_{22})^2 + 4\,a_{12}^2}$$
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/SymEigenValues2by2_test_1.F90)
! - [test 2](|base|EigenUtility/examples/SymEigenValues2by2_test_2.F90)
! - [test 3](|base|EigenUtility/examples/SymEigenValues2by2_test_3.F90)
!   with very small and very large entries
!
! See also: [[SymEigenValues3by3]], [[SymEigenValuesUpto3]]

INTERFACE
  MODULE PURE FUNCTION SymEigenValues2by2(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(2, 2)
    !! symmetric matrix, only the upper triangle is read
    REAL(DFP) :: ans(2)
    !! eigenvalues in increasing order
  END FUNCTION SymEigenValues2by2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 SymEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Eigenvalues of a 3 by 3 symmetric matrix.
!
! Returns the three eigenvalues of a symmetric 3 by 3 matrix in increasing
! order. It uses a closed form, the trigonometric method.
!
! The routine reads only the diagonal and the upper triangle of `mat`.
!
! If `mat` is a multiple of the identity matrix, then $p = 0$ in the
! formula. The routine then sets all eigenvalues to $q$.
!
! Changes:
!   - 2026-12-12: The result is not NaN for a multiple of the identity.
!   - 2026-12-12: The order is also increasing for equal eigenvalues.
!   - 2026-12-12: Equal or close eigenvalues have full accuracy.
!
! Returns:
!   ans : REAL(DFP), shape (3) - eigenvalues in increasing order
!
! Formula:
!   Let $q = \mathrm{tr}(A)/3$ and
!
!   $$p = \sqrt{\frac{1}{6}\left(\sum_{i=1}^{3}(a_{ii} - q)^2
!   + 2\sum_{i<j} a_{ij}^2\right)}$$
!
!   Let $S = A - qI$ and $T = S^2 - \mathrm{tr}(S^2)\,I/3$. The angle
!   $\phi$ is
!
!   $$\phi = \frac{1}{3}\,\mathrm{atan2}\left(\frac{1}{6}
!   \sqrt{(S:S)(T:T) - (S:T)^2},\; \frac{\det S}{2}\right)$$
!
!   The eigenvalues are
!
!   $$\lambda_3 = q + 2p\cos\phi, \qquad
!   \lambda_1 = q + 2p\cos\left(\phi + \frac{2\pi}{3}\right), \qquad
!   \lambda_2 = 3q - \lambda_1 - \lambda_3$$
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/SymEigenValues3by3_test_1.F90)
! - [test 2](|base|EigenUtility/examples/SymEigenValues3by3_test_2.F90)
! - [test 3](|base|EigenUtility/examples/SymEigenValues3by3_test_3.F90)
! - [test 4](|base|EigenUtility/examples/SymEigenValues3by3_test_4.F90)
!   with equal, very small and very large eigenvalues
! - [test 5](|base|EigenUtility/examples/SymEigenValues3by3_test_5.F90)
!   with two equal eigenvalues
! - [test 6](|base|EigenUtility/examples/SymEigenValues3by3_test_6.F90)
!   accuracy for equal and close eigenvalues
!
! See also: [[SymEigenValues2by2]], [[SymEigenValuesUpto3]]

INTERFACE
  MODULE PURE FUNCTION SymEigenValues3by3(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(3, 3)
    !! symmetric matrix, only the upper triangle is read
    REAL(DFP) :: ans(3)
    !! eigenvalues in increasing order
  END FUNCTION SymEigenValues3by3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 SymEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-26
! summary: Eigenvalues of a symmetric matrix of size 1, 2 or 3.
!
! Returns the eigenvalues of a symmetric matrix of size `n`, with `n` equal
! to 1, 2 or 3.
!
! - If `n = 1`, the eigenvalue is `mat(1, 1)`.
! - If `n = 2`, it uses `SymEigenValues2by2`.
! - If `n = 3`, it uses `SymEigenValues3by3`.
!
! @note
! For any other size, the routine stops the program with an error. Use
! [[SymEigenValues]] when the size is not known in advance.
! @endnote
!
! Changes:
!   - 2026-12-12: Any other size stops the program. Before, `ans` was not
!     set.
!
! Returns:
!   ans : REAL(DFP), shape (n) - eigenvalues in increasing order
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/SymEigenValuesUpto3_test_1.F90)
! - [test 2](|base|EigenUtility/examples/SymEigenValuesUpto3_test_2.F90)
!   with a wrong size
!
! See also: [[SymEigenValues]], [[SymEigenValues2by2]],
! [[SymEigenValues3by3]]

INTERFACE
  MODULE PURE FUNCTION SymEigenValuesUpto3(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! symmetric matrix of shape (n, n), with n = 1, 2 or 3
    REAL(DFP) :: ans(SIZE(mat, 1))
    !! eigenvalues in increasing order
  END FUNCTION SymEigenValuesUpto3
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 SymEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-14
! summary: Eigenvalues of a symmetric matrix of any size.
!
! Returns the eigenvalues of a symmetric `n` by `n` matrix in increasing
! order. The routine does not change `mat`.
!
! - If `n = 1`, the eigenvalue is `mat(1, 1)`.
! - If `n = 2`, it uses `SymEigenValues2by2`.
! - If `n = 3`, it uses `SymEigenValues3by3`.
! - If `n >= 4`, it calls `SYEV` of Lapack95 on a copy of `mat`.
!
! @note
! In a build without `USE_LAPACK95`, the case `n >= 4` uses
! `GetSymEigenJacobi`. It is slower for large matrices.
! @endnote
!
! This function is not `PURE`, because it can print an error message.
!
! Changes:
!   - 2026-12-12: The case `n >= 4` also works without Lapack95.
!
! Returns:
!   ans : REAL(DFP), shape (n) - eigenvalues in increasing order
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/SymEigenValues_test_1.F90)
! - [test 2](|base|EigenUtility/examples/SymEigenValues_test_2.F90)
! - [test 3](|base|EigenUtility/examples/SymEigenValues_test_3.F90)
!   with a matrix of size 6
!
! See also: [[GetSymEigenValues]], [[SymEigenValuesUpto3]]

INTERFACE
  MODULE FUNCTION SymEigenValues(mat) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! symmetric matrix of shape (n, n)
    REAL(DFP) :: ans(SIZE(mat, 1))
    !! eigenvalues in increasing order
  END FUNCTION SymEigenValues
END INTERFACE

!----------------------------------------------------------------------------
!                                                                GetSymEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-14
! summary: Eigenvalues of a symmetric matrix, in a subroutine.
!
! Computes the eigenvalues of a symmetric `n` by `n` matrix and stores
! them in `eigenValues` in increasing order. It is the subroutine form of
! [[SymEigenValues]].
!
! The routine copies `mat` first, so `mat` does not change. Use
! [[GetSymEigenValues_]] to avoid the copy.
!
! - If `n = 1`, the eigenvalue is `mat(1, 1)`.
! - If `n = 2`, it uses `SymEigenValues2by2`.
! - If `n = 3`, it uses `SymEigenValues3by3`.
! - If `n >= 4`, it calls `SYEV` of Lapack95.
!
! @note
! In a build without `USE_LAPACK95`, the case `n >= 4` uses
! `GetSymEigenJacobi`. It is slower for large matrices.
! @endnote
!
! Changes:
!   - 2026-12-12: The case `n >= 4` also works without Lapack95.
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/GetSymEigenValues_test_1.F90)
! - [test 2](|base|EigenUtility/examples/GetSymEigenValues_test_2.F90)
!
! See also: [[GetSymEigenValues_]], [[SymEigenValues]]

INTERFACE
  MODULE SUBROUTINE GetSymEigenValues(mat, eigenValues)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! symmetric matrix of shape (n, n), not changed
    REAL(DFP), INTENT(OUT) :: eigenValues(:)
    !! eigenvalues in increasing order, size n
  END SUBROUTINE GetSymEigenValues
END INTERFACE

!----------------------------------------------------------------------------
!                                                                GetSymEigen
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-14
! summary: Eigenvalues of a symmetric matrix, `mat` may be overwritten.
!
! Computes the eigenvalues of a symmetric `n` by `n` matrix and stores
! them in `eigenValues` in increasing order. It works like
! [[GetSymEigenValues]], but it does not copy `mat`.
!
! - If `n = 1`, the eigenvalue is `mat(1, 1)`.
! - If `n = 2`, it uses `SymEigenValues2by2`.
! - If `n = 3`, it uses `SymEigenValues3by3`.
! - If `n >= 4`, it calls `SYEV` of Lapack95.
!
! @warning
! For `n >= 4`, `SYEV` destroys the content of `mat`. Do not use `mat`
! after the call. Call `GetSymEigenValues` if you need it later.
! @endwarning
!
! @note
! In a build without `USE_LAPACK95`, the case `n >= 4` uses
! `GetSymEigenJacobi`. It is slower for large matrices.
! @endnote
!
! Changes:
!   - 2026-12-12: The case `n >= 4` also works without Lapack95.
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/GetSymEigenValues__test_1.F90)
! - [test 2](|base|EigenUtility/examples/GetSymEigenValues__test_2.F90)
!
! See also: [[GetSymEigenValues]], [[SymEigenValues]]

INTERFACE
  MODULE SUBROUTINE GetSymEigenValues_(mat, eigenValues)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! symmetric matrix of shape (n, n), may be overwritten
    REAL(DFP), INTENT(OUT) :: eigenValues(:)
    !! eigenvalues in increasing order, size n
  END SUBROUTINE GetSymEigenValues_
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetSymEigenJacobi@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Eigenvalues and eigenvectors by the Jacobi method.
!
! Computes all eigenvalues and eigenvectors of a real symmetric `n` by `n`
! matrix `mat`. It uses the Jacobi method of plane rotations, as in
! Numerical Recipes in Fortran, page 1225.
!
! - The routine does not change `mat`. It reads only the diagonal and the
!   upper triangle.
! - `eigenValues` holds the eigenvalues in decreasing order.
! - Column `j` of `eigenVectors` is the unit eigenvector of
!   `eigenValues(j)`. The columns are orthonormal.
!
! The method works in sweeps. A sweep visits every entry above the diagonal
! once and skips the entries that are already small.
!
! The routine checks convergence before each sweep. It stops when the sum
! of the absolute values above the diagonal is at most a tolerance. The
! tolerance is `EPSILON(1.0_DFP)` times the sum of all absolute values. It
! scales with `mat`, so the routine also works for very small entries.
!
! @note
! The routine does at most `maxIter` sweeps. If it has not converged by
! then, it returns the current result, sorted as usual. The argument
! `info` tells whether the routine converged. Most matrices need fewer
! than 10 sweeps, so `maxIter = 50` is safe.
! @endnote
!
! Changes:
!   - 2026-12-12: The tolerance is relative to the entries of `mat`.
!   - 2026-12-12: The eigenvalues are always sorted. Added the optional
!     argument `info`.
!   - 2026-12-12: `eigenValues` and `eigenVectors` are `INTENT(OUT)`.
!
! Formula:
!   Let $\Lambda = \mathrm{diag}(\lambda_1, \ldots, \lambda_n)$ with
!   $\lambda_1 \ge \lambda_2 \ge \cdots \ge \lambda_n$, and let $V$ be
!   the matrix of the eigenvectors. Then
!
!   $$A\,V = V\,\Lambda, \qquad V^{\top} V = I$$
!
!   Each rotation $J_{pq}$ zeros the entry $a_{pq}$. The algorithm
!   computes
!
!   $$V = J_{1}\,J_{2}\cdots J_{k}, \qquad
!   \Lambda = V^{\top} A\,V$$
!
! Examples
!
! - [test 1](|base|EigenUtility/examples/GetSymEigenJacobi_test_1.F90)
! - [test 2](|base|EigenUtility/examples/GetSymEigenJacobi_test_2.F90)
! - [test 3](|base|EigenUtility/examples/GetSymEigenJacobi_test_3.F90)
! - [test 4](|base|EigenUtility/examples/GetSymEigenJacobi_test_4.F90)
!   with small entries
! - [test 5](|base|EigenUtility/examples/GetSymEigenJacobi_test_5.F90)
!   with `info`
!
! See also: [[SymEigenValues]]

INTERFACE
  MODULE PURE SUBROUTINE GetSymEigenJacobi(mat, eigenValues, eigenVectors, &
                                           maxIter, info)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! symmetric matrix of shape (n, n), not changed
    REAL(DFP), INTENT(OUT) :: eigenValues(:)
    !! eigenvalues in decreasing order, size n
    REAL(DFP), INTENT(OUT) :: eigenVectors(:, :)
    !! eigenvectors stored in columns, shape (n, n)
    INTEGER(I4B), INTENT(IN) :: maxIter
    !! maximum number of sweeps
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: info
    !! 0 if the routine converged, otherwise 1
  END SUBROUTINE GetSymEigenJacobi
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE EigenUtility

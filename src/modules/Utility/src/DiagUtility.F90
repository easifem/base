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
! date: 2022-12-11
! summary: Routines related to diagonal and tridiagonal dense matrices.
!
! This module works on dense matrices. It builds diagonal and
! tridiagonal matrices. It reads and sets diagonals. It gives the size
! and the indices of a diagonal.
!
! - `Diag` makes a diagonal matrix from a vector.
!   It also extracts one diagonal of a matrix.
! - `SetDiag` sets one diagonal of a matrix.
! - `DiagSize` returns the number of entries on a diagonal.
! - `DiagIndx` returns the row and column indices of a diagonal.
! - `TriDiag` makes a tridiagonal matrix from three vectors.
! - `SetTriDiag` sets the three main diagonals of a matrix.
!
! A diagonal has an integer number `diagNo`. It equals the column index
! minus the row index of the entries on that diagonal.
!
! - `diagNo = 0` is the main diagonal.
! - `diagNo > 0` is a super-diagonal, above the main diagonal.
! - `diagNo < 0` is a sub-diagonal, below the main diagonal.
!
! The vector arguments have kind `Int8`, `Int16`, `Int32`, `Int64`,
! `Real32` or `Real64`. `Diag` also accepts `Int128` when `USE_Int128`
! is defined. The matrices are always `REAL(DFP)`.

MODULE DiagUtility
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: INT8, INT16, INT32, INT64
USE GlobalData, ONLY: REAL32, REAL64

#ifdef USE_Int128
USE GlobalData, ONLY: Int128
#endif

IMPLICIT NONE
PRIVATE

PUBLIC :: Diag
PUBLIC :: SetDiag
PUBLIC :: DiagSize
PUBLIC :: DiagIndx
PUBLIC :: TriDiag
PUBLIC :: SetTriDiag

!----------------------------------------------------------------------------
!                                                                       Diag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Make a diagonal matrix from a vector.
!
! Returns a square matrix with the vector `a` on its main diagonal.
! All other entries are zero.
!
! The result has shape `(n, n)`, where `n = SIZE(a)`.
! Its kind is always `REAL(DFP)`.
!
! - `Diag_1` to `Diag_4` take a vector of kind `Int8`, `Int16`, `Int32`
!   or `Int64`.
! - `Diag_5` and `Diag_6` take a vector of kind `Real32` or `Real64`.
!
! Returns:
!   ans : REAL(DFP), shape (SIZE(a), SIZE(a)) - diagonal matrix
!
! Formula:
!   $$ ans_{ij} = a_i \delta_{ij}, \qquad 1 \le i,j \le n $$
!
! Examples
!
! - [test 1](|base|Utility/examples/Diag_test_1.F90)
!   with a `REAL64` vector
! - [test 4](|base|Utility/examples/Diag_test_4.F90)
!   with an `INTEGER(I4B)` vector
! - [test 5](|base|Utility/examples/Diag_test_5.F90)
!   with an empty vector
!
! See also: [[Diag]], [[SetDiag]]

INTERFACE Diag
  MODULE PURE FUNCTION Diag_1(a) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_1

  MODULE PURE FUNCTION Diag_2(a) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_2

  MODULE PURE FUNCTION Diag_3(a) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_3

  MODULE PURE FUNCTION Diag_4(a) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_4

  MODULE PURE FUNCTION Diag_5(a) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_5

  MODULE PURE FUNCTION Diag_6(a) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_6
END INTERFACE Diag

!----------------------------------------------------------------------------
!                                                                      Diag
!----------------------------------------------------------------------------

#ifdef USE_Int128

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Make diagonal matrix from Int128 vector.
!
! Returns a square matrix with the `Int128` vector `a` on its main
! diagonal. All other entries are zero.
!
! This routine exists only when `USE_Int128` is defined.
! It works like `Diag_1` to `Diag_6`.
!
! Returns:
!   ans : REAL(DFP), shape (SIZE(a), SIZE(a)) - diagonal matrix
!
! Formula:
!   $$ ans_{ij} = a_i \delta_{ij} $$
!
! See also: [[Diag]]

INTERFACE Diag
  MODULE PURE FUNCTION Diag_7(a) RESULT(Ans)
    INTEGER(Int128), INTENT(IN) :: a(:)
    !! main diagonal of the result, `SIZE(a) = n`
    REAL(DFP) :: ans(SIZE(a), SIZE(a))
    !! diagonal matrix of shape `(n, n)`
  END FUNCTION Diag_7
END INTERFACE Diag

#endif

!----------------------------------------------------------------------------
!                                                                       Diag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Get the diagNo-th diagonal of a matrix.
!
! Returns one diagonal of the matrix `mat` as a vector.
! The matrix can be square or rectangular.
! The argument `diagNo` selects the diagonal.
!
! - `diagNo = 0` gives the main diagonal.
! - `diagNo > 0` gives a super-diagonal.
! - `diagNo < 0` gives a sub-diagonal.
!
! The size of `ans` is `DiagSize(SIZE(mat, 1), SIZE(mat, 2), diagNo)`.
! If the diagonal lies outside the matrix, `ans` is empty.
!
! Changes:
!   - 2026-12-12: added support for rectangular matrices
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE, entries of the diagonal
!
! Formula:
!   $$ ans_i = \begin{cases}
!   A_{i,i+k} & k \ge 0 \\
!   A_{i-k,i} & k < 0
!   \end{cases} $$
!
!   for $1 \le i \le \mathrm{SIZE}(ans)$, where $k$ = `diagNo`.
!
! Examples
!
! - [test 2](|base|Utility/examples/Diag_test_2.F90)
!   every diagonal of a 5 x 5 matrix
! - [test 5](|base|Utility/examples/Diag_test_5.F90)
!   diagonals outside the matrix
! - [test 6](|base|Utility/examples/Diag_test_6.F90)
!   rectangular matrices
!
! See also: [[SetDiag]], [[DiagSize]]

INTERFACE Diag
  MODULE PURE FUNCTION Diag_8(mat, diagNo) RESULT(ans)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! square or rectangular matrix
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! entries of the diagonal
  END FUNCTION Diag_8
END INTERFACE Diag

!----------------------------------------------------------------------------
!                                                                   SetDiag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Set the diagNo-th diagonal of a matrix.
!
! Sets one diagonal of the matrix `mat` from the vector `d`.
! The matrix can be square or rectangular.
! The argument `diagNo` selects the diagonal.
! Other entries of `mat` keep their values.
!
! - `diagNo = 0` sets the main diagonal.
! - `diagNo > 0` sets a super-diagonal.
! - `diagNo < 0` sets a sub-diagonal.
!
! The vector `d` has kind `Int8`, `Int16`, `Int32`, `Int64`, `Real32` or
! `Real64`.
!
! Let `n = DiagSize(SIZE(mat, 1), SIZE(mat, 2), diagNo)`.
! The diagonal has `n` entries.
!
! - If `SIZE(d) = 1`, every entry of the diagonal gets the value `d(1)`.
! - Otherwise entry `i` of the diagonal gets the value `d(i)`.
! - If the diagonal lies outside the matrix, `mat` does not change.
!
! @note
! The routine does not check sizes. `SIZE(d)` must be 1 or at least `n`.
! @endnote
!
! Changes:
!   - 2026-12-12: added support for rectangular matrices
!
! Formula:
!   $$ A_{i,i+k} = d_i \; (k \ge 0), \qquad
!   A_{i-k,i} = d_i \; (k < 0) $$
!
!   for $1 \le i \le n$, where $k$ = `diagNo`.
!   If `SIZE(d) = 1`, use $d_1$ in place of $d_i$.
!
! Examples
!
! - [test 1](|base|Utility/examples/SetDiag_test_1.F90)
!   with vectors of full size
! - [test 2](|base|Utility/examples/SetDiag_test_2.F90)
!   with a vector of size 1
! - [test 3](|base|Utility/examples/SetDiag_test_3.F90)
!   with `INTEGER(I4B)` vectors and longer vectors
! - [test 4](|base|Utility/examples/SetDiag_test_4.F90)
!   rectangular matrices
!
! See also: [[Diag]], [[DiagSize]], [[SetTriDiag]]

INTERFACE SetDiag
  MODULE PURE SUBROUTINE SetDiag1(mat, d, diagNo)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! square or rectangular matrix
    INTEGER(INT8), INTENT(IN) :: d(:)
    !! values of the diagonal, size 1 or at least its length
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
  END SUBROUTINE SetDiag1
  MODULE PURE SUBROUTINE SetDiag2(mat, d, diagNo)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! square or rectangular matrix
    INTEGER(INT16), INTENT(IN) :: d(:)
    !! values of the diagonal, size 1 or at least its length
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
  END SUBROUTINE SetDiag2
  MODULE PURE SUBROUTINE SetDiag3(mat, d, diagNo)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! square or rectangular matrix
    INTEGER(INT32), INTENT(IN) :: d(:)
    !! values of the diagonal, size 1 or at least its length
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
  END SUBROUTINE SetDiag3
  MODULE PURE SUBROUTINE SetDiag4(mat, d, diagNo)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! square or rectangular matrix
    INTEGER(INT64), INTENT(IN) :: d(:)
    !! values of the diagonal, size 1 or at least its length
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
  END SUBROUTINE SetDiag4
  MODULE PURE SUBROUTINE SetDiag5(mat, d, diagNo)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! square or rectangular matrix
    REAL(REAL32), INTENT(IN) :: d(:)
    !! values of the diagonal, size 1 or at least its length
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
  END SUBROUTINE SetDiag5
  MODULE PURE SUBROUTINE SetDiag6(mat, d, diagNo)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! square or rectangular matrix
    REAL(REAL64), INTENT(IN) :: d(:)
    !! values of the diagonal, size 1 or at least its length
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
  END SUBROUTINE SetDiag6
END INTERFACE SetDiag

!----------------------------------------------------------------------------
!                                                                  DiagSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Size of a diagonal of a square matrix.
!
! Returns the number of entries on the `diagNo`-th diagonal of an
! `n x n` matrix. The result is 0 if the diagonal lies outside the matrix.
!
! For example, the first super-diagonal of a (3, 3) matrix has 2 entries.
! Its first sub-diagonal has 2 entries too.
!
! Returns:
!   ans : INTEGER(I4B) - size of the diagonal
!
! Formula:
!   $$ ans = \max(n - |k|,\, 0) $$
!
!   where $k$ = `diagNo`.
!
! Examples
!
! - [test 1](|base|Utility/examples/DiagSize_test_1.F90)
!   with a 4 x 4 matrix
!
! See also: [[DiagSize]]

INTERFACE DiagSize
  MODULE PURE FUNCTION DiagSize1(n, diagNo) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of the matrix
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
    INTEGER(I4B) :: ans
    !! number of entries on the diagonal
  END FUNCTION DiagSize1
END INTERFACE DiagSize

!----------------------------------------------------------------------------
!                                                               DiagSize
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Size of a diagonal of a rectangle matrix.
!
! Returns the number of entries on the `diagNo`-th diagonal of an
! `m x n` matrix. `m` is the number of rows and `n` is the number of
! columns. The result is 0 if the diagonal lies outside the matrix.
!
! For example, the first super-diagonal of a (4, 7) matrix has 4 entries.
!
! Returns:
!   ans : INTEGER(I4B) - size of the diagonal
!
! Formula:
!   $$ ans = \begin{cases}
!   \min(m,\, n-k) & 0 \le k \le n \\
!   \min(n,\, m+k) & -m \le k < 0 \\
!   0 & \text{otherwise}
!   \end{cases} $$
!
!   where $k$ = `diagNo`.
!
! Examples
!
! - [test 1](|base|Utility/examples/DiagSize_test_1.F90)
!   with a 4 x 4, a 4 x 7 and a 7 x 4 matrix
! - [test 2](|base|Utility/examples/DiagSize_test_2.F90)
!   with several shapes and every `diagNo`
!
! See also: [[DiagIndx]]

INTERFACE DiagSize
  MODULE PURE FUNCTION DiagSize2(m, n, diagNo) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows in matrix
    INTEGER(I4B), INTENT(IN) :: n
    !! number of columns in a matrix
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
    INTEGER(I4B) :: ans
    !! number of entries on the diagonal
  END FUNCTION DiagSize2
END INTERFACE DiagSize

!----------------------------------------------------------------------------
!                                                               DiagIndx
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Indices of the entries on a diagonal of a matrix.
!
! Returns the row and column indices of the entries on the `diagNo`-th
! diagonal of an `m x n` matrix. `m` is the number of rows and `n` is the
! number of columns.
!
! The result `ans` is an integer array with two columns.
!
! - `ans(:, 1)` holds the row indices.
! - `ans(:, 2)` holds the column indices.
! - The entries run from the top left to the bottom right.
!
! The number of rows of `ans` is `DiagSize(m, n, diagNo)`.
! It is zero if the diagonal lies outside the matrix.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, shape (DiagSize(m, n, diagNo), 2)
!
! Formula:
!   $$ (ans_{l,1}, ans_{l,2}) = \begin{cases}
!   (l,\, l+k) & k \ge 0 \\
!   (l-k,\, l) & k < 0
!   \end{cases} $$
!
!   where $k$ = `diagNo` and $1 \le l \le$ `DiagSize(m, n, k)`.
!
! Examples
!
! - [test 1](|base|Utility/examples/DiagIndx_test_1.F90)
!   with a 4 x 4 and a 4 x 7 matrix
! - [test 2](|base|Utility/examples/DiagIndx_test_2.F90)
!   with several shapes and every `diagNo`
!
! See also: [[DiagSize]]

INTERFACE DiagIndx
  MODULE PURE FUNCTION DiagIndx(m, n, diagNo) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows in matrix
    INTEGER(I4B), INTENT(IN) :: n
    !! number of columns in a matrix
    INTEGER(I4B), INTENT(IN) :: diagNo
    !! diagonal number
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! row and column indices, shape `(DiagSize(m, n, diagNo), 2)`
  END FUNCTION DiagIndx
END INTERFACE DiagIndx

!----------------------------------------------------------------------------
!                                                               SetTriDiag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Set the three diagonals of a tridiagonal matrix.
!
! Sets the main diagonal and the first super- and sub-diagonals of the
! matrix `mat`. Other entries of `mat` keep their values.
! The matrix can be square or rectangular.
!
! - `d` is the main diagonal.
! - `da` is the super-diagonal. The letter a stands for above.
! - `db` is the sub-diagonal. The letter b stands for below.
!
! The three vectors have the same kind. It is `Int8`, `Int16`, `Int32`,
! `Int64`, `Real32` or `Real64`.
!
! A vector of size 1 sets its whole diagonal to that value. Any other
! vector needs at least as many entries as its diagonal. `DiagSize` gives
! that number. It is `n` for `d` and `n - 1` for `da` and `db`, if `mat`
! has shape `(n, n)`.
!
! @warning
! The routine does not check sizes. Wrong sizes can read out of bounds.
! @endwarning
!
! Changes:
!   - 2026-12-12: added support for rectangular matrices
!
! Formula:
!   $$ A_{ii} = d_i, \quad A_{i,i+1} = da_i, \quad A_{i+1,i} = db_i $$
!
! Examples
!
! - [test 1](|base|Utility/examples/SetTriDiag_test_1.F90)
!   with vectors of full size
! - [test 2](|base|Utility/examples/SetTriDiag_test_2.F90)
!   with vectors of size 1
! - [test 3](|base|Utility/examples/SetTriDiag_test_3.F90)
!   with `INTEGER(I4B)` vectors and longer vectors
! - [test 4](|base|Utility/examples/SetTriDiag_test_4.F90)
!   rectangular matrices
!
! See also: [[SetDiag]], [[DiagSize]], [[Tridiag]]

INTERFACE SetTriDiag
  MODULE PURE SUBROUTINE SetTriDiag1(mat, d, da, db)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! tri diagonal matrix dense form
    INTEGER(INT8), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT8), INTENT(IN) :: da(:)
    !! super-diagonal, (a, for above)
    INTEGER(INT8), INTENT(IN) :: db(:)
    !! sub-diagonal (b for below)
  END SUBROUTINE SetTriDiag1

  MODULE PURE SUBROUTINE SetTriDiag2(mat, d, da, db)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! tri diagonal matrix dense form
    INTEGER(INT16), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT16), INTENT(IN) :: da(:)
    !! super-diagonal, (a, for above)
    INTEGER(INT16), INTENT(IN) :: db(:)
    !! sub-diagonal (b for below)
  END SUBROUTINE SetTriDiag2

  MODULE PURE SUBROUTINE SetTriDiag3(mat, d, da, db)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! tri diagonal matrix dense form
    INTEGER(INT32), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT32), INTENT(IN) :: da(:)
    !! super-diagonal, (a, for above)
    INTEGER(INT32), INTENT(IN) :: db(:)
    !! sub-diagonal (b for below)
  END SUBROUTINE SetTriDiag3

  MODULE PURE SUBROUTINE SetTriDiag4(mat, d, da, db)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! tri diagonal matrix dense form
    INTEGER(INT64), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT64), INTENT(IN) :: da(:)
    !! super-diagonal, (a, for above)
    INTEGER(INT64), INTENT(IN) :: db(:)
    !! sub-diagonal (b for below)
  END SUBROUTINE SetTriDiag4

  MODULE PURE SUBROUTINE SetTriDiag5(mat, d, da, db)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! tri diagonal matrix dense form
    REAL(REAL32), INTENT(IN) :: d(:)
    !! main diagonal
    REAL(REAL32), INTENT(IN) :: da(:)
    !! super-diagonal, (a, for above)
    REAL(REAL32), INTENT(IN) :: db(:)
    !! sub-diagonal (b for below)
  END SUBROUTINE SetTriDiag5

  MODULE PURE SUBROUTINE SetTriDiag6(mat, d, da, db)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! tri diagonal matrix dense form
    REAL(REAL64), INTENT(IN) :: d(:)
    !! main diagonal
    REAL(REAL64), INTENT(IN) :: da(:)
    !! super-diagonal, (a, for above)
    REAL(REAL64), INTENT(IN) :: db(:)
    !! sub-diagonal (b for below)
  END SUBROUTINE SetTriDiag6
END INTERFACE SetTriDiag

!----------------------------------------------------------------------------
!                                                                   Tridiag
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-11
! summary: Make a tridiagonal matrix from main, sub, super diagonal.
!
! Makes a square matrix from a main diagonal and two other diagonals.
! All other entries are zero.
!
! - `d` is the main diagonal. The result has shape `(n, n)`, where
!   `n = SIZE(d)`.
! - `da` is the super-diagonal.
! - `db` is the sub-diagonal.
!
! The three vectors have the same kind. It is `Int8`, `Int16`, `Int32`,
! `Int64`, `Real32` or `Real64`. The result is always `REAL(DFP)`.
!
! The optional `diagNo` sets the distance of `da` and `db` from the main
! diagonal. The default is 1, which gives a standard tridiagonal matrix.
! A larger value gives a banded matrix. The routine uses `ABS(diagNo)`.
!
! If `SIZE(da) = 1`, every entry of the super-diagonal is `da(1)`.
! The same holds for `db` and the sub-diagonal.
! Otherwise `da` and `db` need at least `n - ABS(diagNo)` entries.
!
! If `diagNo = 0`, the result is `Diag(d)`. The routine ignores `da` and
! `db`.
!
! Changes:
!   - 2026-12-12: `diagNo = 0` gives `Diag(d)`
!
! Returns:
!   ans : REAL(DFP), shape (SIZE(d), SIZE(d)) - tridiagonal matrix
!
! Formula:
!   $$ ans_{ii} = d_i, \quad ans_{i,i+k} = da_i, \quad
!   ans_{i+k,i} = db_i $$
!
!   where $k$ = `ABS(diagNo)`, $k \ge 1$, and all other entries are zero.
!
! Examples
!
! - [test 1](|base|Utility/examples/TriDiag_test_1.F90)
!   with `diagNo = 1`
! - [test 2](|base|Utility/examples/TriDiag_test_2.F90)
!   with `diagNo = 2`
! - [test 3](|base|Utility/examples/TriDiag_test_3.F90)
!   with the default `diagNo`
! - [test 4](|base|Utility/examples/TriDiag_test_4.F90)
!   with `INTEGER(I4B)` vectors and a 1 x 1 matrix
! - [test 5](|base|Utility/examples/TriDiag_test_5.F90)
!   with `diagNo = 0`
!
! See also: [[SetTriDiag]], [[Diag]]

INTERFACE Tridiag
  MODULE PURE FUNCTION Tridiag_1(d, da, db, diagNo) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT8), INTENT(IN) :: da(:)
    !! super diagonal
    INTEGER(INT8), INTENT(IN) :: db(:)
    !! subdiagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! sub and super diagonal number, default is 1
    !! `diagNo` should be positive
    REAL(DFP) :: ans(SIZE(d), SIZE(d))
    !! tridiagonal matrix of shape `(n, n)`, `n = SIZE(d)`
  END FUNCTION Tridiag_1

  MODULE PURE FUNCTION Tridiag_2(d, da, db, diagNo) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT16), INTENT(IN) :: da(:)
    !! super diagonal
    INTEGER(INT16), INTENT(IN) :: db(:)
    !! subdiagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! sub and super diagonal number, default is 1
    !! `diagNo` should be positive
    REAL(DFP) :: ans(SIZE(d), SIZE(d))
    !! tridiagonal matrix of shape `(n, n)`, `n = SIZE(d)`
  END FUNCTION Tridiag_2

  MODULE PURE FUNCTION Tridiag_3(d, da, db, diagNo) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT32), INTENT(IN) :: da(:)
    !! super diagonal
    INTEGER(INT32), INTENT(IN) :: db(:)
    !! subdiagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! sub and super diagonal number, default is 1
    !! `diagNo` should be positive
    REAL(DFP) :: ans(SIZE(d), SIZE(d))
    !! tridiagonal matrix of shape `(n, n)`, `n = SIZE(d)`
  END FUNCTION Tridiag_3

  MODULE PURE FUNCTION Tridiag_4(d, da, db, diagNo) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: d(:)
    !! main diagonal
    INTEGER(INT64), INTENT(IN) :: da(:)
    !! super diagonal
    INTEGER(INT64), INTENT(IN) :: db(:)
    !! subdiagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! sub and super diagonal number, default is 1
    !! `diagNo` should be positive
    REAL(DFP) :: ans(SIZE(d), SIZE(d))
    !! tridiagonal matrix of shape `(n, n)`, `n = SIZE(d)`
  END FUNCTION Tridiag_4

  MODULE PURE FUNCTION Tridiag_5(d, da, db, diagNo) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: d(:)
    !! main diagonal
    REAL(REAL32), INTENT(IN) :: da(:)
    !! super diagonal
    REAL(REAL32), INTENT(IN) :: db(:)
    !! subdiagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! sub and super diagonal number, default is 1
    !! `diagNo` should be positive
    REAL(DFP) :: ans(SIZE(d), SIZE(d))
    !! tridiagonal matrix of shape `(n, n)`, `n = SIZE(d)`
  END FUNCTION Tridiag_5

  MODULE PURE FUNCTION Tridiag_6(d, da, db, diagNo) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: d(:)
    !! main diagonal
    REAL(REAL64), INTENT(IN) :: da(:)
    !! super diagonal
    REAL(REAL64), INTENT(IN) :: db(:)
    !! subdiagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! sub and super diagonal number, default is 1
    !! `diagNo` should be positive
    REAL(DFP) :: ans(SIZE(d), SIZE(d))
    !! tridiagonal matrix of shape `(n, n)`, `n = SIZE(d)`
  END FUNCTION Tridiag_6

END INTERFACE Tridiag

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DiagUtility

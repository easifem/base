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
! date: 2022-12-21
! summary: Get and set the upper and lower triangular parts of a matrix
!
! This module gets and sets the upper and lower triangular parts of a
! square or rectangular matrix.
! It follows the idea of `triu`, `tril`, `triu_indices` and
! `tril_indices` in numpy.
!
! - `TriuIndx` and `TrilIndx` return the (row, column) indices of the
!   upper or lower triangle.
! - `Triu` and `Tril` return the triangle as a full matrix with zeros
!   elsewhere.
!   With the argument `flate` they return the triangle as a vector.
! - `GetTriu` and `GetTril` do the same as subroutines.
!   The rank of `lu` selects a matrix or a vector.
! - `SetTriu` and `SetTril` set the triangle of a matrix.
!   The new values come from a matrix, a vector or a scalar.
!
! The diagonal number `diagNo` selects where the triangle starts.
! Its default is 0, the main diagonal.
! A positive value selects a super-diagonal above the main diagonal.
! A negative value selects a sub-diagonal below the main diagonal.
!
! The upper triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
! The lower triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
! A `diagNo` outside the matrix also works.
! The triangle is then empty or equal to the whole matrix.
!
! The index arrays and the vectors list the entries diagonal by
! diagonal, not row by row as numpy does.
! The upper triangle starts at diagonal `diagNo` and moves up to the
! last super-diagonal.
! The lower triangle starts at diagonal `diagNo` and moves down to the
! last sub-diagonal.
! Within a diagonal the entries go from top-left to bottom-right.
! Example: a (3, 3) matrix with `diagNo = 0` has this upper triangle.
! The order is (1,1), (2,2), (3,3), (1,2), (2,3), (1,3).

MODULE TriagUtility
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: TriuIndx
PUBLIC :: TrilIndx
PUBLIC :: Tril
PUBLIC :: Triu
PUBLIC :: GetTril
PUBLIC :: GetTriu
PUBLIC :: SetTril
PUBLIC :: SetTriu

!----------------------------------------------------------------------------
!                                                                    TriuIndx
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Indices of the upper triangle of an (m, n) matrix
!
! Returns the (row, column) indices of the upper triangle of an
! (m, n) matrix.
! The triangle holds the entries `(i, j)` with `j - i >= diagNo`.
! The row indices are in `ans(:, 1)`.
! The column indices are in `ans(:, 2)`.
!
! The list runs diagonal by diagonal.
! It starts at diagonal `diagNo` and moves up to the last
! super-diagonal.
! Within a diagonal the entries go from top-left to bottom-right.
!
! The result is empty when `diagNo >= n`.
! It holds all `m * n` entries when `diagNo <= -(m - 1)`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(2) - indices of the triangle
!
! Formula:
!   $$\{(i, j) : 1 \le i \le m,\ 1 \le j \le n,\ j - i \ge k\}$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/TriuIndx_test_1.F90)
! - [test 3](|base|TriagUtility/examples/TriuIndx_test_3.F90)
!   with `diagNo` far outside the matrix
!
! See also: [[TriuIndx]], [[TrilIndx]]

INTERFACE TriuIndx
  MODULE PURE FUNCTION TriuIndx_1(m, n, diagNo) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: n
    !! number of columns, default = m
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! indices of the upper triangle
    !! `SIZE(ans, 2)` is 2
    !! ans(:, 1) contains the row indices
    !! ans(:, 2) contains the column indices
  END FUNCTION TriuIndx_1
END INTERFACE TriuIndx

!----------------------------------------------------------------------------
!                                                                    TriuIndx
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Indices of the upper triangle of a matrix
!
! Returns the (row, column) indices of the upper triangle of the matrix
! `A`.
! The function reads only the shape of `A`.
! It does not read the values, and `A` can have any type.
!
! The result is the same as `TriuIndx(SIZE(A, 1), SIZE(A, 2), diagNo)`.
! The row indices are in `ans(:, 1)`.
! The column indices are in `ans(:, 2)`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(2) - indices of the triangle
!
! Formula:
!   $$\{(i, j) : j - i \ge k\},\quad (m, n) = \mathrm{SHAPE}(A)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/TriuIndx_test_2.F90)
!
! See also: [[TriuIndx]]

INTERFACE TriuIndx
  MODULE PURE FUNCTION TriuIndx_2(A, diagNo) RESULT(ans)
    CLASS(*), INTENT(IN) :: A(:, :)
    !! matrix of any type, only its shape matters
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! indices of the upper triangle
    !! `SIZE(ans, 2)` is 2
    !! ans(:, 1) contains the row indices
    !! ans(:, 2) contains the column indices
  END FUNCTION TriuIndx_2
END INTERFACE TriuIndx

!----------------------------------------------------------------------------
!                                                                    TrilIndx
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Indices of the lower triangle of an (m, n) matrix
!
! Returns the (row, column) indices of the lower triangle of an
! (m, n) matrix.
! The triangle holds the entries `(i, j)` with `j - i <= diagNo`.
! The row indices are in `ans(:, 1)`.
! The column indices are in `ans(:, 2)`.
!
! The list runs diagonal by diagonal.
! It starts at diagonal `diagNo` and moves down to the last
! sub-diagonal.
! Within a diagonal the entries go from top-left to bottom-right.
!
! The result is empty when `diagNo <= -m`.
! It holds all `m * n` entries when `diagNo >= n - 1`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(2) - indices of the triangle
!
! Formula:
!   $$\{(i, j) : 1 \le i \le m,\ 1 \le j \le n,\ j - i \le k\}$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/TrilIndx_test_1.F90)
! - [test 3](|base|TriagUtility/examples/TrilIndx_test_3.F90)
!   with `diagNo` far outside the matrix
!
! See also: [[TrilIndx]], [[TriuIndx]]

INTERFACE TrilIndx
  MODULE PURE FUNCTION TrilIndx_1(m, n, diagNo) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: n
    !! number of columns, default = m
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! indices of the lower triangle
    !! `SIZE(ans, 2)` is 2
    !! ans(:, 1) contains the row indices
    !! ans(:, 2) contains the column indices
  END FUNCTION TrilIndx_1
END INTERFACE TrilIndx

!----------------------------------------------------------------------------
!                                                                    TrilIndx
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Indices of the lower triangle of a matrix
!
! Returns the (row, column) indices of the lower triangle of the matrix
! `A`.
! The function reads only the shape of `A`.
! It does not read the values, and `A` can have any type.
!
! The result is the same as `TrilIndx(SIZE(A, 1), SIZE(A, 2), diagNo)`.
! The row indices are in `ans(:, 1)`.
! The column indices are in `ans(:, 2)`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(2) - indices of the triangle
!
! Formula:
!   $$\{(i, j) : j - i \le k\},\quad (m, n) = \mathrm{SHAPE}(A)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/TrilIndx_test_2.F90)
!
! See also: [[TrilIndx]]

INTERFACE TrilIndx
  MODULE PURE FUNCTION TrilIndx_2(A, diagNo) RESULT(ans)
    CLASS(*), INTENT(IN) :: A(:, :)
    !! matrix of any type, only its shape matters
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! indices of the lower triangle
    !! `SIZE(ans, 2)` is 2
    !! ans(:, 1) contains the row indices
    !! ans(:, 2) contains the column indices
  END FUNCTION TrilIndx_2
END INTERFACE TrilIndx

!----------------------------------------------------------------------------
!                                                                        Triu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Returns the upper triangular part of a matrix
!
! Returns the upper triangle of the matrix `A` as a full matrix.
! The triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
! The function sets all other entries of the result to zero.
!
! The function exists for `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32`
! and `INT64` matrices.
! The result has the shape, type and kind of `A`.
!
! Returns:
!   ans : REAL or INTEGER, rank(2) - upper triangle as a full matrix
!
! Formula:
!   $$u_{ij} = \begin{cases}
!     a_{ij}, & j - i \ge k \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/Triu_test_1.F90)
!
! See also: [[Triu]], [[TriuIndx]]

INTERFACE Triu
  MODULE PURE FUNCTION Triu_1(A, diagNo) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! upper triangular matrix, zero below diagonal `diagNo`
  END FUNCTION Triu_1

  MODULE PURE FUNCTION Triu_2(A, diagNo) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL64) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! upper triangular matrix, zero below diagonal `diagNo`
  END FUNCTION Triu_2

  MODULE PURE FUNCTION Triu_3(A, diagNo) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT8) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! upper triangular matrix, zero below diagonal `diagNo`
  END FUNCTION Triu_3

  MODULE PURE FUNCTION Triu_4(A, diagNo) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT16) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! upper triangular matrix, zero below diagonal `diagNo`
  END FUNCTION Triu_4

  MODULE PURE FUNCTION Triu_5(A, diagNo) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT32) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! upper triangular matrix, zero below diagonal `diagNo`
  END FUNCTION Triu_5

  MODULE PURE FUNCTION Triu_6(A, diagNo) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT64) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! upper triangular matrix, zero below diagonal `diagNo`
  END FUNCTION Triu_6
END INTERFACE Triu

!----------------------------------------------------------------------------
!                                                                        Triu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Returns the upper triangular part of a matrix as a vector
!
! Returns the upper triangle of the matrix `A` as a vector.
! The triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
!
! The vector lists the entries diagonal by diagonal.
! It starts at diagonal `diagNo` and moves up to the last
! super-diagonal.
! Within a diagonal the entries go from top-left to bottom-right.
! The order is the order of the rows of `TriuIndx(A, diagNo)`.
!
! The function exists for `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32`
! and `INT64` matrices.
! The result has the type and kind of `A`.
! Its size is zero when the triangle is empty.
!
! @note
! `flate` only selects this vector version of `Triu`.
! Its value is not used, so `flate = .FALSE.` also returns a vector.
! @endnote
!
! Returns:
!   ans : REAL or INTEGER, ALLOCATABLE, rank(1) - upper triangle as a vector
!
! Formula:
!   $$v_p = a_{i_p j_p}, \quad (i_p, j_p) = \mathrm{TriuIndx}(A, k)(p, :)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/Triu_test_2.F90)
!
! See also: [[Triu]], [[TriuIndx]]

INTERFACE Triu
  MODULE PURE FUNCTION Triu_7(A, flate, diagNo) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), ALLOCATABLE :: ans(:)
    !! upper triangle as a vector, diagonal by diagonal
  END FUNCTION Triu_7
  MODULE PURE FUNCTION Triu_8(A, flate, diagNo) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL64), ALLOCATABLE :: ans(:)
    !! upper triangle as a vector, diagonal by diagonal
  END FUNCTION Triu_8
  MODULE PURE FUNCTION Triu_9(A, flate, diagNo) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT8), ALLOCATABLE :: ans(:)
    !! upper triangle as a vector, diagonal by diagonal
  END FUNCTION Triu_9
  MODULE PURE FUNCTION Triu_10(A, flate, diagNo) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT16), ALLOCATABLE :: ans(:)
    !! upper triangle as a vector, diagonal by diagonal
  END FUNCTION Triu_10
  MODULE PURE FUNCTION Triu_11(A, flate, diagNo) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT32), ALLOCATABLE :: ans(:)
    !! upper triangle as a vector, diagonal by diagonal
  END FUNCTION Triu_11
  MODULE PURE FUNCTION Triu_12(A, flate, diagNo) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT64), ALLOCATABLE :: ans(:)
    !! upper triangle as a vector, diagonal by diagonal
  END FUNCTION Triu_12
END INTERFACE Triu

!----------------------------------------------------------------------------
!                                                                        Tril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Returns the lower triangular part of a matrix
!
! Returns the lower triangle of the matrix `A` as a full matrix.
! The triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
! The function sets all other entries of the result to zero.
!
! The function exists for `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32`
! and `INT64` matrices.
! The result has the shape, type and kind of `A`.
!
! Returns:
!   ans : REAL or INTEGER, rank(2) - lower triangle as a full matrix
!
! Formula:
!   $$u_{ij} = \begin{cases}
!     a_{ij}, & j - i \le k \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/Tril_test_1.F90)
!
! See also: [[Tril]], [[TrilIndx]]

INTERFACE Tril
  MODULE PURE FUNCTION Tril_1(A, diagNo) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! lower triangular matrix, zero above diagonal `diagNo`
  END FUNCTION Tril_1

  MODULE PURE FUNCTION Tril_2(A, diagNo) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL64) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! lower triangular matrix, zero above diagonal `diagNo`
  END FUNCTION Tril_2

  MODULE PURE FUNCTION Tril_3(A, diagNo) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT8) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! lower triangular matrix, zero above diagonal `diagNo`
  END FUNCTION Tril_3

  MODULE PURE FUNCTION Tril_4(A, diagNo) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT16) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! lower triangular matrix, zero above diagonal `diagNo`
  END FUNCTION Tril_4

  MODULE PURE FUNCTION Tril_5(A, diagNo) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT32) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! lower triangular matrix, zero above diagonal `diagNo`
  END FUNCTION Tril_5

  MODULE PURE FUNCTION Tril_6(A, diagNo) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT64) :: ans(SIZE(A, 1), SIZE(A, 2))
    !! lower triangular matrix, zero above diagonal `diagNo`
  END FUNCTION Tril_6
END INTERFACE Tril

!----------------------------------------------------------------------------
!                                                                        Tril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Returns the lower triangular part of a matrix as a vector
!
! Returns the lower triangle of the matrix `A` as a vector.
! The triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
!
! The vector lists the entries diagonal by diagonal.
! It starts at diagonal `diagNo` and moves down to the last
! sub-diagonal.
! Within a diagonal the entries go from top-left to bottom-right.
! The order is the order of the rows of `TrilIndx(A, diagNo)`.
!
! The function exists for `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32`
! and `INT64` matrices.
! The result has the type and kind of `A`.
! Its size is zero when the triangle is empty.
!
! @note
! `flate` only selects this vector version of `Tril`.
! Its value is not used, so `flate = .FALSE.` also returns a vector.
! @endnote
!
! Returns:
!   ans : REAL or INTEGER, ALLOCATABLE, rank(1) - lower triangle as a vector
!
! Formula:
!   $$v_p = a_{i_p j_p}, \quad (i_p, j_p) = \mathrm{TrilIndx}(A, k)(p, :)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/Tril_test_2.F90)
!
! See also: [[Tril]], [[TrilIndx]]

INTERFACE Tril
  MODULE PURE FUNCTION Tril_7(A, flate, diagNo) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), ALLOCATABLE :: ans(:)
    !! lower triangle as a vector, diagonal by diagonal
  END FUNCTION Tril_7
  MODULE PURE FUNCTION Tril_8(A, flate, diagNo) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL64), ALLOCATABLE :: ans(:)
    !! lower triangle as a vector, diagonal by diagonal
  END FUNCTION Tril_8
  MODULE PURE FUNCTION Tril_9(A, flate, diagNo) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT8), ALLOCATABLE :: ans(:)
    !! lower triangle as a vector, diagonal by diagonal
  END FUNCTION Tril_9
  MODULE PURE FUNCTION Tril_10(A, flate, diagNo) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT16), ALLOCATABLE :: ans(:)
    !! lower triangle as a vector, diagonal by diagonal
  END FUNCTION Tril_10
  MODULE PURE FUNCTION Tril_11(A, flate, diagNo) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT32), ALLOCATABLE :: ans(:)
    !! lower triangle as a vector, diagonal by diagonal
  END FUNCTION Tril_11
  MODULE PURE FUNCTION Tril_12(A, flate, diagNo) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), INTENT(IN) :: flate
    !! selects the vector version, the value is not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default is 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    INTEGER(INT64), ALLOCATABLE :: ans(:)
    !! lower triangle as a vector, diagonal by diagonal
  END FUNCTION Tril_12
END INTERFACE Tril

!----------------------------------------------------------------------------
!                                                                     GetTriu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Gets the upper triangular part of a matrix
!
! Copies the upper triangle of `A` into `lu`.
! The routine sets every other entry of `lu` to zero.
! The triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! `lu` should have the shape of `A`.
! If `lu` is larger, the triangle goes into `lu(1:m, 1:n)`, where
! `(m, n)` is the shape of `A`.
! If `lu` is smaller, the routine skips the entries outside `lu`.
!
! The argument order is `(A, lu, diagNo)`, as in [[SetTriu]].
! Hence `CALL GetTriu(A, lu)` works.
!
! Changes:
!   - 2026-12-12: `lu` can have another shape than `A`
!   - 2026-12-12: The argument order is `(A, lu, diagNo)`.
!     It was `(A, diagNo, lu)`.
!
! Formula:
!   $$lu_{ij} = \begin{cases}
!     a_{ij}, & j - i \ge k \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/GetTriu_test_1.F90)
! - [test 3](|base|TriagUtility/examples/GetTriu_test_3.F90)
!   with `lu` larger and smaller than `A`
! - [test 5](|base|TriagUtility/examples/GetTriu_test_5.F90)
!   positional arguments
!
! See also: [[Triu]], [[TriuIndx]], [[GetTril]]

INTERFACE GetTriu
  MODULE PURE SUBROUTINE GetTriu_1(A, lu, diagNo)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(OUT) :: lu(:, :)
    !! upper triangle of `A`, zero elsewhere
  END SUBROUTINE GetTriu_1

  MODULE PURE SUBROUTINE GetTriu_2(A, lu, diagNo)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(OUT) :: lu(:, :)
    !! upper triangle of `A`, zero elsewhere
  END SUBROUTINE GetTriu_2

  MODULE PURE SUBROUTINE GetTriu_3(A, lu, diagNo)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), INTENT(OUT) :: lu(:, :)
    !! upper triangle of `A`, zero elsewhere
  END SUBROUTINE GetTriu_3

  MODULE PURE SUBROUTINE GetTriu_4(A, lu, diagNo)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), INTENT(OUT) :: lu(:, :)
    !! upper triangle of `A`, zero elsewhere
  END SUBROUTINE GetTriu_4

  MODULE PURE SUBROUTINE GetTriu_5(A, lu, diagNo)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), INTENT(OUT) :: lu(:, :)
    !! upper triangle of `A`, zero elsewhere
  END SUBROUTINE GetTriu_5

  MODULE PURE SUBROUTINE GetTriu_6(A, lu, diagNo)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), INTENT(OUT) :: lu(:, :)
    !! upper triangle of `A`, zero elsewhere
  END SUBROUTINE GetTriu_6
END INTERFACE GetTriu

!----------------------------------------------------------------------------
!                                                                     GetTriu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Gets the upper triangular part of a matrix as a vector
!
! Copies the upper triangle of `A` into the vector `lu`.
! The triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
!
! The routine allocates `lu` to the number of triangle entries.
! The entries follow the order of the index list of [[TriuIndx]].
! That order runs diagonal by diagonal, starting at diagonal `diagNo`.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! @note
! The rank of `lu` selects this version of `GetTriu`.
! `flate` has no effect, so leave it out.
! Use keywords then, for example `CALL GetTriu(A=A, lu=lu)`.
! @endnote
!
! Changes:
!   - 2026-12-12: `flate` is optional
!   - 2026-12-12: The argument order is `(A, flate, lu, diagNo)`.
!     It was `(A, flate, diagNo, lu)`.
!
! Formula:
!   $$lu_p = a_{i_p j_p}, \quad (i_p, j_p) = TriuIndx(A, k)(p, :)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/GetTriu_test_2.F90)
! - [test 4](|base|TriagUtility/examples/GetTriu_test_4.F90)
!   without `flate`
!
! See also: [[Triu]], [[TriuIndx]], [[GetTril]]

INTERFACE GetTriu
  MODULE PURE SUBROUTINE GetTriu_7(A, flate, lu, diagNo)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! upper triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTriu_7
  MODULE PURE SUBROUTINE GetTriu_8(A, flate, lu, diagNo)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! upper triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTriu_8
  MODULE PURE SUBROUTINE GetTriu_9(A, flate, lu, diagNo)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! upper triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTriu_9
  MODULE PURE SUBROUTINE GetTriu_10(A, flate, lu, diagNo)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! upper triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTriu_10
  MODULE PURE SUBROUTINE GetTriu_11(A, flate, lu, diagNo)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! upper triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTriu_11
  MODULE PURE SUBROUTINE GetTriu_12(A, flate, lu, diagNo)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! upper triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTriu_12
END INTERFACE GetTriu

!----------------------------------------------------------------------------
!                                                                     GetTril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Gets the lower triangular part of a matrix
!
! Copies the lower triangle of `A` into `lu`.
! The routine sets every other entry of `lu` to zero.
! The triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! `lu` should have the shape of `A`.
! If `lu` is larger, the triangle goes into `lu(1:m, 1:n)`, where
! `(m, n)` is the shape of `A`.
! If `lu` is smaller, the routine skips the entries outside `lu`.
!
! The argument order is `(A, lu, diagNo)`, as in [[SetTril]].
! Hence `CALL GetTril(A, lu)` works.
!
! Changes:
!   - 2026-12-12: `lu` can have another shape than `A`
!   - 2026-12-12: The argument order is `(A, lu, diagNo)`.
!     It was `(A, diagNo, lu)`.
!
! Formula:
!   $$lu_{ij} = \begin{cases}
!     a_{ij}, & j - i \le k \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/GetTril_test_1.F90)
! - [test 3](|base|TriagUtility/examples/GetTril_test_3.F90)
!   with `lu` larger and smaller than `A`
! - [test 5](|base|TriagUtility/examples/GetTriu_test_5.F90)
!   positional arguments
!
! See also: [[Tril]], [[TrilIndx]], [[GetTriu]]

INTERFACE GetTril
  MODULE PURE SUBROUTINE GetTril_1(A, lu, diagNo)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(OUT) :: lu(:, :)
    !! lower triangle of `A`, zero elsewhere
  END SUBROUTINE GetTril_1

  MODULE PURE SUBROUTINE GetTril_2(A, lu, diagNo)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(OUT) :: lu(:, :)
    !! lower triangle of `A`, zero elsewhere
  END SUBROUTINE GetTril_2

  MODULE PURE SUBROUTINE GetTril_3(A, lu, diagNo)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), INTENT(OUT) :: lu(:, :)
    !! lower triangle of `A`, zero elsewhere
  END SUBROUTINE GetTril_3

  MODULE PURE SUBROUTINE GetTril_4(A, lu, diagNo)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), INTENT(OUT) :: lu(:, :)
    !! lower triangle of `A`, zero elsewhere
  END SUBROUTINE GetTril_4

  MODULE PURE SUBROUTINE GetTril_5(A, lu, diagNo)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), INTENT(OUT) :: lu(:, :)
    !! lower triangle of `A`, zero elsewhere
  END SUBROUTINE GetTril_5

  MODULE PURE SUBROUTINE GetTril_6(A, lu, diagNo)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), INTENT(OUT) :: lu(:, :)
    !! lower triangle of `A`, zero elsewhere
  END SUBROUTINE GetTril_6
END INTERFACE GetTril

!----------------------------------------------------------------------------
!                                                                     GetTril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Gets the lower triangular part of a matrix as a vector
!
! Copies the lower triangle of `A` into the vector `lu`.
! The triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
!
! The routine allocates `lu` to the number of triangle entries.
! The entries follow the order of the index list of [[TrilIndx]].
! That order runs diagonal by diagonal, starting at diagonal `diagNo`.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! @note
! The rank of `lu` selects this version of `GetTril`.
! `flate` has no effect, so leave it out.
! Use keywords then, for example `CALL GetTril(A=A, lu=lu)`.
! @endnote
!
! Changes:
!   - 2026-12-12: `flate` is optional
!   - 2026-12-12: The argument order is `(A, flate, lu, diagNo)`.
!     It was `(A, flate, diagNo, lu)`.
!
! Formula:
!   $$lu_p = a_{i_p j_p}, \quad (i_p, j_p) = TrilIndx(A, k)(p, :)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/GetTril_test_2.F90)
! - [test 4](|base|TriagUtility/examples/GetTriu_test_4.F90)
!   without `flate`
!
! See also: [[Tril]], [[TrilIndx]], [[GetTriu]]

INTERFACE GetTril
  MODULE PURE SUBROUTINE GetTril_7(A, flate, lu, diagNo)
    REAL(REAL32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! lower triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTril_7
  MODULE PURE SUBROUTINE GetTril_8(A, flate, lu, diagNo)
    REAL(REAL64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! lower triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTril_8
  MODULE PURE SUBROUTINE GetTril_9(A, flate, lu, diagNo)
    INTEGER(INT8), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! lower triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTril_9
  MODULE PURE SUBROUTINE GetTril_10(A, flate, lu, diagNo)
    INTEGER(INT16), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! lower triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTril_10
  MODULE PURE SUBROUTINE GetTril_11(A, flate, lu, diagNo)
    INTEGER(INT32), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! lower triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTril_11
  MODULE PURE SUBROUTINE GetTril_12(A, flate, lu, diagNo)
    INTEGER(INT64), INTENT(IN) :: A(:, :)
    !! input matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), ALLOCATABLE, INTENT(OUT) :: lu(:)
    !! lower triangle of `A` as a vector
    !! allocated by the routine
  END SUBROUTINE GetTril_12
END INTERFACE GetTril

!----------------------------------------------------------------------------
!                                                                     SetTriu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Sets the upper triangular part of a matrix from a matrix
!
! Copies the upper triangle of the matrix `lu` into `A`.
! The triangle holds the entries `(i, j)` with `j - i >= diagNo`.
! The other entries of `A` are not changed.
!
! The routine reads only the entries of `lu` at the triangle positions.
! If `lu` is smaller than `A`, the triangle entries of `A` outside the
! shape of `lu` are not changed.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! Formula:
!   $$a_{ij} \leftarrow lu_{ij}, \quad j - i \ge k$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/SetTriu_test_1.F90)
! - [test 4](|base|TriagUtility/examples/SetTriu_test_4.F90)
!   with `lu` smaller than `A`
!
! See also: [[Triu]], [[TriuIndx]], [[SetTril]]

INTERFACE SetTriu
  MODULE PURE SUBROUTINE SetTriu_1(A, lu, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTriu_1

  MODULE PURE SUBROUTINE SetTriu_2(A, lu, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTriu_2

  MODULE PURE SUBROUTINE SetTriu_3(A, lu, diagNo)
    INTEGER(INT8), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTriu_3

  MODULE PURE SUBROUTINE SetTriu_4(A, lu, diagNo)
    INTEGER(INT16), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTriu_4

  MODULE PURE SUBROUTINE SetTriu_5(A, lu, diagNo)
    INTEGER(INT32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTriu_5

  MODULE PURE SUBROUTINE SetTriu_6(A, lu, diagNo)
    INTEGER(INT64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTriu_6
END INTERFACE SetTriu

!----------------------------------------------------------------------------
!                                                                     SetTriu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Sets the upper triangular part of a matrix from a vector
!
! Copies the vector `lu` into the upper triangle of `A`.
! The triangle holds the entries `(i, j)` with `j - i >= diagNo`.
! The other entries of `A` are not changed.
!
! The routine writes `lu(p)` to the `p`-th triangle entry.
! The entries follow the order of the index list of [[TriuIndx]].
! That order runs diagonal by diagonal, starting at diagonal `diagNo`.
! This is the inverse of `Triu(A, flate, diagNo)`.
!
! `SIZE(lu)` should equal the number of triangle entries.
! If `lu` is shorter, the routine sets only the first `SIZE(lu)`
! entries.
! If `lu` is longer, it ignores the extra values.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! @note
! The rank of `lu` selects this version of `SetTriu`.
! `flate` has no effect, so leave it out.
! Use keywords then, for example `CALL SetTriu(A=A, lu=lu)`.
! @endnote
!
! Changes:
!   - 2026-12-12: `flate` is optional
!
! Formula:
!   $$a_{i_p j_p} \leftarrow lu_p, \quad
!     (i_p, j_p) = TriuIndx(A, k)(p, :)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/SetTriu_test_2.F90)
! - [test 4 of GetTriu](|base|TriagUtility/examples/GetTriu_test_4.F90)
!   without `flate`
! - [test 4](|base|TriagUtility/examples/SetTriu_test_4.F90)
!   with `lu` shorter than the triangle
!
! See also: [[Triu]], [[TriuIndx]], [[SetTril]]

INTERFACE SetTriu
  MODULE PURE SUBROUTINE SetTriu_7(A, flate, lu, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTriu_7
  MODULE PURE SUBROUTINE SetTriu_8(A, flate, lu, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTriu_8
  MODULE PURE SUBROUTINE SetTriu_9(A, flate, lu, diagNo)
    INTEGER(INT8), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTriu_9
  MODULE PURE SUBROUTINE SetTriu_10(A, flate, lu, diagNo)
    INTEGER(INT16), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTriu_10
  MODULE PURE SUBROUTINE SetTriu_11(A, flate, lu, diagNo)
    INTEGER(INT32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTriu_11
  MODULE PURE SUBROUTINE SetTriu_12(A, flate, lu, diagNo)
    INTEGER(INT64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTriu_12
END INTERFACE SetTriu

!----------------------------------------------------------------------------
!                                                                     SetTriu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Sets the upper triangular part of a matrix to a scalar
!
! Sets every entry of the upper triangle of `A` to `val`.
! The triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
! The other entries of `A` are not changed.
!
! `A` can be `REAL32` or `REAL64`.
! `val` can be `REAL32`, `REAL64` or `INTEGER(I4B)`.
! The routine converts `val` to the kind of `A`.
! For an integer matrix see [[SetTriu_19]].
!
! Formula:
!   $$a_{ij} \leftarrow \mathrm{val}, \quad j - i \ge k$$
!
! Examples
!
! - [test 3](|base|TriagUtility/examples/SetTriu_test_3.F90)
!
! See also: [[TriuIndx]], [[SetTril]]

INTERFACE SetTriu
  MODULE PURE SUBROUTINE SetTriu_13(A, val, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTriu_13

  MODULE PURE SUBROUTINE SetTriu_14(A, val, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTriu_14

  MODULE PURE SUBROUTINE SetTriu_15(A, val, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(I4B), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTriu_15

  MODULE PURE SUBROUTINE SetTriu_16(A, val, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL32), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTriu_16

  MODULE PURE SUBROUTINE SetTriu_17(A, val, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTriu_17

  MODULE PURE SUBROUTINE SetTriu_18(A, val, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(I4B), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTriu_18
END INTERFACE SetTriu

!----------------------------------------------------------------------------
!                                                                     SetTriu
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Sets the upper triangular part of an integer matrix to a scalar
!
! Sets every entry of the upper triangle of `A` to `val`.
! The triangle holds the entries `A(i, j)` with `j - i >= diagNo`.
! The other entries of `A` are not changed.
!
! `A` can be `INT8`, `INT16`, `INT32` or `INT64`.
! `val` has the same kind as `A`.
!
! Formula:
!   $$a_{ij} \leftarrow \mathrm{val}, \quad j - i \ge k$$
!
! Examples
!
! - [test 5](|base|TriagUtility/examples/SetTriu_test_5.F90)
!
! See also: [[SetTriu_13]], [[SetTril]]

INTERFACE SetTriu
  MODULE PURE SUBROUTINE SetTriu_19(A, val, diagNo)
    INTEGER(INT8), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(INT8), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTriu_19

  MODULE PURE SUBROUTINE SetTriu_20(A, val, diagNo)
    INTEGER(INT16), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(INT16), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTriu_20

  MODULE PURE SUBROUTINE SetTriu_21(A, val, diagNo)
    INTEGER(INT32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(INT32), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTriu_21

  MODULE PURE SUBROUTINE SetTriu_22(A, val, diagNo)
    INTEGER(INT64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its upper triangle changes
    INTEGER(INT64), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTriu_22
END INTERFACE SetTriu

!----------------------------------------------------------------------------
!                                                                     SetTril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Sets the lower triangular part of a matrix from a matrix
!
! Copies the lower triangle of the matrix `lu` into `A`.
! The triangle holds the entries `(i, j)` with `j - i <= diagNo`.
! The other entries of `A` are not changed.
!
! The routine reads only the entries of `lu` at the triangle positions.
! If `lu` is smaller than `A`, the triangle entries of `A` outside the
! shape of `lu` are not changed.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! Formula:
!   $$a_{ij} \leftarrow lu_{ij}, \quad j - i \le k$$
!
! Examples
!
! - [test 1](|base|TriagUtility/examples/SetTril_test_1.F90)
! - [test 4](|base|TriagUtility/examples/SetTriu_test_4.F90)
!   with `lu` smaller than `A`
!
! See also: [[Tril]], [[TrilIndx]], [[SetTriu]]

INTERFACE SetTril
  MODULE PURE SUBROUTINE SetTril_1(A, lu, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTril_1

  MODULE PURE SUBROUTINE SetTril_2(A, lu, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTril_2

  MODULE PURE SUBROUTINE SetTril_3(A, lu, diagNo)
    INTEGER(INT8), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTril_3

  MODULE PURE SUBROUTINE SetTril_4(A, lu, diagNo)
    INTEGER(INT16), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTril_4

  MODULE PURE SUBROUTINE SetTril_5(A, lu, diagNo)
    INTEGER(INT32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTril_5

  MODULE PURE SUBROUTINE SetTril_6(A, lu, diagNo)
    INTEGER(INT64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), INTENT(IN) :: lu(:, :)
    !! source matrix
  END SUBROUTINE SetTril_6
END INTERFACE SetTril

!----------------------------------------------------------------------------
!                                                                     SetTril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Sets the lower triangular part of a matrix from a vector
!
! Copies the vector `lu` into the lower triangle of `A`.
! The triangle holds the entries `(i, j)` with `j - i <= diagNo`.
! The other entries of `A` are not changed.
!
! The routine writes `lu(p)` to the `p`-th triangle entry.
! The entries follow the order of the index list of [[TrilIndx]].
! That order runs diagonal by diagonal, starting at diagonal `diagNo`.
! This is the inverse of `Tril(A, flate, diagNo)`.
!
! `SIZE(lu)` should equal the number of triangle entries.
! If `lu` is shorter, the routine sets only the first `SIZE(lu)`
! entries.
! If `lu` is longer, it ignores the extra values.
!
! `A` can be `REAL32`, `REAL64`, `INT8`, `INT16`, `INT32` or `INT64`.
! `lu` has the same type and kind as `A`.
!
! @note
! The rank of `lu` selects this version of `SetTril`.
! `flate` has no effect, so leave it out.
! Use keywords then, for example `CALL SetTril(A=A, lu=lu)`.
! @endnote
!
! Changes:
!   - 2026-12-12: `flate` is optional
!
! Formula:
!   $$a_{i_p j_p} \leftarrow lu_p, \quad
!     (i_p, j_p) = TrilIndx(A, k)(p, :)$$
!
! Examples
!
! - [test 2](|base|TriagUtility/examples/SetTril_test_2.F90)
! - [test 4 of GetTriu](|base|TriagUtility/examples/GetTriu_test_4.F90)
!   without `flate`
! - [test 4](|base|TriagUtility/examples/SetTriu_test_4.F90)
!   with `lu` shorter than the triangle
!
! See also: [[Tril]], [[TrilIndx]], [[SetTriu]]

INTERFACE SetTril
  MODULE PURE SUBROUTINE SetTril_7(A, flate, lu, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTril_7
  MODULE PURE SUBROUTINE SetTril_8(A, flate, lu, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTril_8
  MODULE PURE SUBROUTINE SetTril_9(A, flate, lu, diagNo)
    INTEGER(INT8), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT8), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTril_9
  MODULE PURE SUBROUTINE SetTril_10(A, flate, lu, diagNo)
    INTEGER(INT16), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT16), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTril_10
  MODULE PURE SUBROUTINE SetTril_11(A, flate, lu, diagNo)
    INTEGER(INT32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT32), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTril_11
  MODULE PURE SUBROUTINE SetTril_12(A, flate, lu, diagNo)
    INTEGER(INT64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: flate
    !! not used, kept for old callers
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(INT64), INTENT(IN) :: lu(:)
    !! values of the triangle entries
  END SUBROUTINE SetTril_12
END INTERFACE SetTril

!----------------------------------------------------------------------------
!                                                                     SetTril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-21
! summary: Sets the lower triangular part of a matrix to a scalar
!
! Sets every entry of the lower triangle of `A` to `val`.
! The triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
! The other entries of `A` are not changed.
!
! `A` can be `REAL32` or `REAL64`.
! `val` can be `REAL32`, `REAL64` or `INTEGER(I4B)`.
! The routine converts `val` to the kind of `A`.
! For an integer matrix see [[SetTril_19]].
!
! Formula:
!   $$a_{ij} \leftarrow \mathrm{val}, \quad j - i \le k$$
!
! Examples
!
! - [test 3](|base|TriagUtility/examples/SetTril_test_3.F90)
!
! See also: [[TrilIndx]], [[SetTriu]]

INTERFACE SetTril
  MODULE PURE SUBROUTINE SetTril_13(A, val, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    !! `diagNo > 0` means super-diagonal
    !! `diagNo < 0` means sub-diagonal
    REAL(REAL32), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTril_13

  MODULE PURE SUBROUTINE SetTril_14(A, val, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTril_14

  MODULE PURE SUBROUTINE SetTril_15(A, val, diagNo)
    REAL(REAL32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(I4B), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTril_15

  MODULE PURE SUBROUTINE SetTril_16(A, val, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL32), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTril_16

  MODULE PURE SUBROUTINE SetTril_17(A, val, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    REAL(REAL64), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTril_17

  MODULE PURE SUBROUTINE SetTril_18(A, val, diagNo)
    REAL(REAL64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
    INTEGER(I4B), INTENT(IN) :: val
    !! value for the triangle entries
  END SUBROUTINE SetTril_18
END INTERFACE SetTril

!----------------------------------------------------------------------------
!                                                                     SetTril
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Sets the lower triangular part of an integer matrix to a scalar
!
! Sets every entry of the lower triangle of `A` to `val`.
! The triangle holds the entries `A(i, j)` with `j - i <= diagNo`.
! The other entries of `A` are not changed.
!
! `A` can be `INT8`, `INT16`, `INT32` or `INT64`.
! `val` has the same kind as `A`.
!
! Formula:
!   $$a_{ij} \leftarrow \mathrm{val}, \quad j - i \le k$$
!
! Examples
!
! - [test 5](|base|TriagUtility/examples/SetTriu_test_5.F90)
!
! See also: [[SetTril_13]], [[SetTriu]]

INTERFACE SetTril
  MODULE PURE SUBROUTINE SetTril_19(A, val, diagNo)
    INTEGER(INT8), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(INT8), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTril_19

  MODULE PURE SUBROUTINE SetTril_20(A, val, diagNo)
    INTEGER(INT16), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(INT16), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTril_20

  MODULE PURE SUBROUTINE SetTril_21(A, val, diagNo)
    INTEGER(INT32), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(INT32), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTril_21

  MODULE PURE SUBROUTINE SetTril_22(A, val, diagNo)
    INTEGER(INT64), INTENT(INOUT) :: A(:, :)
    !! matrix to modify, only its lower triangle changes
    INTEGER(INT64), INTENT(IN) :: val
    !! value for the triangle entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: diagNo
    !! first diagonal of the triangle, default = 0
  END SUBROUTINE SetTril_22
END INTERFACE SetTril

END MODULE TriagUtility

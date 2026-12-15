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
! date: 2022-12-12
! summary: Makes a symmetric matrix from one triangle of a matrix.
!
! This module builds a symmetric matrix from the upper or lower triangle
! of a square dense matrix.
!
! - [[Sym]] returns a new matrix and leaves the input unchanged.
! - [[GetSym]] changes the matrix in place and needs no extra memory.
!
! Both routines work with `INT8`, `INT16`, `INT32`, `INT64`, `REAL32`
! and `REAL64` matrices.

MODULE SymUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: Sym
PUBLIC :: GetSym

!----------------------------------------------------------------------------
!                                                                       Sym
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-12
! summary: Returns a symmetric matrix from the upper or lower triangle.
!
! Returns a symmetric copy of the square matrix `mat`. The input `mat`
! does not change.
!
! - `from = "U"` or `"u"` uses the upper triangle, with the diagonal.
!   The lower triangle of `ans` is its mirror.
! - `from = "L"` or `"l"` uses the lower triangle, with the diagonal.
!   The upper triangle of `ans` is its mirror.
!
! The function exists for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32`
! and `REAL64` matrices. For a large matrix, use [[GetSym]], which
! works in place.
!
! @warning
! `mat` must be square. The function does not check this.
! A rectangular `mat` can cause out-of-bounds access.
! @endwarning
!
! @warning
! `from` must be one of the four letters above. The function does not
! check this. With any other value, `ans` has undefined values.
! @endwarning
!
! Returns:
!   ans : symmetric matrix, same type, kind and shape as `mat`
!
! Formula:
!   $$ ans_{ij} = mat_{ij} \quad (i \le j, \ from = U) $$
!   $$ ans_{ij} = mat_{ji} \quad (i > j, \ from = U) $$
!   $$ ans_{ij} = mat_{ij} \quad (i \ge j, \ from = L) $$
!   $$ ans_{ij} = mat_{ji} \quad (i < j, \ from = L) $$
!
! Examples
!
! - [test 1](|base|SymUtility/examples/Sym_test_1.F90)
!   with an integer matrix
! - [test 2](|base|SymUtility/examples/Sym_test_2.F90)
!   with a real matrix
!
! See also: [[GetSym]]

INTERFACE Sym
  MODULE PURE FUNCTION Sym_Int8(mat, from) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to use: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
    INTEGER(INT8) :: ans(SIZE(mat, 1), SIZE(mat, 2))
    !! symmetric matrix, same shape as `mat`
  END FUNCTION Sym_Int8

  MODULE PURE FUNCTION Sym_Int16(mat, from) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to use: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
    INTEGER(INT16) :: ans(SIZE(mat, 1), SIZE(mat, 2))
    !! symmetric matrix, same shape as `mat`
  END FUNCTION Sym_Int16

  MODULE PURE FUNCTION Sym_Int32(mat, from) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to use: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
    INTEGER(INT32) :: ans(SIZE(mat, 1), SIZE(mat, 2))
    !! symmetric matrix, same shape as `mat`
  END FUNCTION Sym_Int32

  MODULE PURE FUNCTION Sym_Int64(mat, from) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to use: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
    INTEGER(INT64) :: ans(SIZE(mat, 1), SIZE(mat, 2))
    !! symmetric matrix, same shape as `mat`
  END FUNCTION Sym_Int64

  MODULE PURE FUNCTION Sym_Real32(mat, from) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to use: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
    REAL(REAL32) :: ans(SIZE(mat, 1), SIZE(mat, 2))
    !! symmetric matrix, same shape as `mat`
  END FUNCTION Sym_Real32

  MODULE PURE FUNCTION Sym_Real64(mat, from) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to use: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
    REAL(REAL64) :: ans(SIZE(mat, 1), SIZE(mat, 2))
    !! symmetric matrix, same shape as `mat`
  END FUNCTION Sym_Real64
END INTERFACE Sym

!----------------------------------------------------------------------------
!                                                                    GetSym
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-12-12
! summary: Makes a matrix symmetric in place from one of its triangles.
!
! Overwrites one triangle of the square matrix `mat` with the mirror of
! the other triangle. On return `mat` is symmetric.
!
! The result equals `mat = Sym(mat, from)`. The routine needs no extra
! memory.
!
! - `from = "U"` or `"u"` keeps the upper triangle and copies it into
!   the lower triangle.
! - `from = "L"` or `"l"` keeps the lower triangle and copies it into
!   the upper triangle.
! - The diagonal does not change.
!
! The routine exists for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32`
! and `REAL64` matrices.
!
! @warning
! `mat` must be square. The routine does not check this.
! It accesses memory out of bounds if `mat` has more rows than columns.
! @endwarning
!
! @note
! `from` must be one of the four letters above. With any other value,
! `mat` stays unchanged.
! @endnote
!
! Formula:
!   $$ mat_{ij} \leftarrow mat_{ji} \quad (i > j, \ from = U) $$
!   $$ mat_{ji} \leftarrow mat_{ij} \quad (i > j, \ from = L) $$
!
! Examples
!
! - [test 1](|base|SymUtility/examples/GetSym_test_1.F90)
!   with an integer matrix
! - [test 2](|base|SymUtility/examples/GetSym_test_2.F90)
!   with a real matrix
!
! See also: [[Sym]]

INTERFACE GetSym
  MODULE PURE SUBROUTINE GetSym_Int8(mat, from)
    INTEGER(INT8), INTENT(INOUT) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`; symmetric on return
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to keep: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
  END SUBROUTINE GetSym_Int8

  MODULE PURE SUBROUTINE GetSym_Int16(mat, from)
    INTEGER(INT16), INTENT(INOUT) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`; symmetric on return
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to keep: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
  END SUBROUTINE GetSym_Int16

  MODULE PURE SUBROUTINE GetSym_Int32(mat, from)
    INTEGER(INT32), INTENT(INOUT) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`; symmetric on return
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to keep: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
  END SUBROUTINE GetSym_Int32

  MODULE PURE SUBROUTINE GetSym_Int64(mat, from)
    INTEGER(INT64), INTENT(INOUT) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`; symmetric on return
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to keep: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
  END SUBROUTINE GetSym_Int64

  MODULE PURE SUBROUTINE GetSym_Real32(mat, from)
    REAL(REAL32), INTENT(INOUT) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`; symmetric on return
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to keep: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
  END SUBROUTINE GetSym_Real32

  MODULE PURE SUBROUTINE GetSym_Real64(mat, from)
    REAL(REAL64), INTENT(INOUT) :: mat(:, :)
    !! square matrix, `SIZE(mat, 1) = SIZE(mat, 2)`; symmetric on return
    CHARACTER(1), INTENT(IN) :: from
    !! triangle to keep: `"U"` or `"u"` for the upper one,
    !! `"L"` or `"l"` for the lower one
  END SUBROUTINE GetSym_Real64
END INTERFACE GetSym

END MODULE SymUtility

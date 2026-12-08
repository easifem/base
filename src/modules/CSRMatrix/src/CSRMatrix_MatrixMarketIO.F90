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

MODULE CSRMatrix_MatrixMarketIO
USE GlobalData, ONLY: DFPC, I4B, DFP, LGT, stdout, stderr, stdin
IMPLICIT NONE
PRIVATE

!----------------------------------------------------------------------------
!                                                               ParseHeader
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-19
! summary: Split the first line of a Matrix Market file into five words.
!
! This routine splits the header line of a Matrix Market file into
! words. Blanks separate the words.
!
! A valid header has exactly five words, for example
! `%%MatrixMarket matrix coordinate real general`.
! The routine copies them into `h1` to `h5`, in order.
! It does not change the case of the words.
! It does not check their values.
!
! If the line does not have five words, the routine sets `ierr` to a
! nonzero value and `errmsg` to a message. The `h1` to `h5` are then
! not set.
!
! @note
! If the line has fewer or more than five words, `ierr` equals the
! number of words in the line. If the line has no words, `ierr` is -10.
! @endnote
!
! See also: [[MMRead]]

INTERFACE
  MODULE SUBROUTINE ParseHeader(aline, h1, h2, h3, h4, h5, ierr, errmsg)
    CHARACTER(*), INTENT(IN) :: aline
    !! header line of the file
    CHARACTER(*), INTENT(OUT) :: h1
    !! first word, the banner `%%MatrixMarket`
    CHARACTER(*), INTENT(OUT) :: h2
    !! second word, the object, for example `matrix`
    CHARACTER(*), INTENT(OUT) :: h3
    !! third word, the format: `coordinate` or `array`
    CHARACTER(*), INTENT(OUT) :: h4
    !! fourth word, the field: `real`, `integer`, `complex` or `pattern`
    CHARACTER(*), INTENT(OUT) :: h5
    !! fifth word, the symmetry, for example `general` or `symmetric`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! error code, 0 on success
    CHARACTER(*), INTENT(OUT) :: errmsg
    !! error message, empty on success
  END SUBROUTINE ParseHeader
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 MMRead
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-19
! summary: Read a sparse matrix in Matrix Market format from a unit.
!
! This routine reads a matrix in Matrix Market format from an open file.
! For the format, see
! https://math.nist.gov/MatrixMarket/formats.html
!
! The routine does the following.
!
! 1. Reads the header line and checks its words.
! 2. Skips the comment lines, which start with `%`.
! 3. Reads the size line.
! 4. Reads the entries into `indx`, `jndx` and a value array.
!
! The header words are not case sensitive.
! The routine returns them in `rep`, `field` and `symm` as written in
! the file.
!
! For `rep = "coordinate"`, the size line has the rows, the columns and
! the number of entries. Each entry line has the form `i j value`.
!
! For `rep = "array"`, the size line has the rows and the columns.
! Each data line has one value, in column-major order, without
! indices. The routine fills `indx` and `jndx` itself. The stored part
! depends on `symm`:
!
! - `general`: all entries, so `nnz` is `rows * cols`;
! - `symmetric` and `hermitian`: the lower triangle with the diagonal;
! - `skew-symmetric`: the lower triangle without the diagonal.
!
! The `pattern` field is not allowed with `array`; it is an error.
!
! The value array depends on `field`.
! Pass `rval` for a `real` field and `ival` for an `integer` field.
! The routine prints a message and returns if the array is missing.
!
! @note
! The `complex` field is not supported yet.
! @endnote
!
! For a `pattern` field, the routine reads only `indx` and `jndx`.
!
! On an error the routine prints a message to `stderr` and returns
! early. The outputs are then not reliable. If `ierr` is present, it is
! 0 on success and nonzero on an error. A file that ends before the
! size line, or that has fewer entries than the size line gives, is an
! error.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/MMRead_test_1.F90)
!   real, general matrix with comment lines
! - [test 2](|base|CSRMatrix/examples/MMRead_test_2.F90)
!   integer, symmetric matrix
! - [test 3](|base|CSRMatrix/examples/MMRead_test_3.F90)
!   pattern matrix
! - [test 4](|base|CSRMatrix/examples/MMRead_test_4.F90)
!   error flag `ierr`
! - [test 5](|base|CSRMatrix/examples/MMRead_test_5.F90)
!   array format, general and symmetric
! - [test 6](|base|CSRMatrix/examples/MMRead_test_6.F90)
!   file that ends in the comments
!
! See also: [[ParseHeader]]

INTERFACE
  MODULE SUBROUTINE MMRead(unitno, rep, field, symm, rows, cols, nnz, &
      & indx, jndx, rval, ival, cval, ierr)
    INTEGER(I4B), INTENT(IN) :: unitno
    !! unit number of the open file, positioned at its first line
    CHARACTER(*), INTENT(OUT) :: rep
    !! format word of the header
    !! `coordinate`: sparse matrix, one line per entry
    !! `array`: dense matrix
    CHARACTER(*), INTENT(OUT) :: field
    !! field word of the header: `real`, `integer`, `pattern` or `complex`
    CHARACTER(*), INTENT(OUT) :: symm
    !! symmetry word of the header
    !! `general`: no symmetry
    !! `symmetric`: the matrix is symmetric
    !! `skew-symmetric`: the matrix is skew-symmetric
    !! `hermitian`: the matrix is Hermitian
    INTEGER(I4B), INTENT(OUT) :: rows
    !! number of rows of the matrix
    INTEGER(I4B), INTENT(OUT) :: cols
    !! number of columns of the matrix
    INTEGER(I4B), INTENT(OUT) :: nnz
    !! number of entries stored in the file
    INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: indx(:)
    !! row index of each entry, size `nnz`
    INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: jndx(:)
    !! column index of each entry, size `nnz`
    REAL(DFP), OPTIONAL, ALLOCATABLE, INTENT(OUT) :: rval(:)
    !! values of the entries, size `nnz`; needed when `field` is `real`
    INTEGER(I4B), OPTIONAL, ALLOCATABLE, INTENT(OUT) :: ival(:)
    !! values of the entries, size `nnz`; needed when `field` is `integer`
    COMPLEX(DFPC), OPTIONAL, ALLOCATABLE, INTENT(OUT) :: cval(:)
    !! reserved for the `complex` field, which is not supported yet
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ierr
    !! 0 if the file was read without error, nonzero otherwise
  END SUBROUTINE MMRead
END INTERFACE

PUBLIC :: MMRead

!----------------------------------------------------------------------------
!                                                                 MMRead
!----------------------------------------------------------------------------

END MODULE CSRMatrix_MatrixMarketIO

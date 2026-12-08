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

MODULE CSRMatrix_IOMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE

PRIVATE
PUBLIC :: Display
PUBLIC :: SPY
PUBLIC :: IMPORT

INTEGER(I4B), PARAMETER, PUBLIC :: SPARSE_FMT_CSR = 0
!! file format code: compressed sparse row
INTEGER(I4B), PARAMETER, PUBLIC :: SPARSE_FMT_COO = 1
!! file format code: coordinate (Matrix Market), used by `IMPORT`

!----------------------------------------------------------------------------
!                                                        Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Displays the content of a sparse matrix
!
! Writes the message `Msg`, followed by the matrix, to a unit.
! The output has these parts:
!
! 1. the CSR ownership flag, the total dimension and the matrix property;
! 2. the sparsity pattern;
! 3. the matrix entries, row by row.
!
! If the values of `obj` are not allocated, the routine writes only
! the pattern, without entries. If the pattern (`IA` or `JA`) is not
! allocated, the routine writes only parts 1 and 2.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Display_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Display_test_2.F90)
!   matrix without values and empty matrix
!
! See also: [[CSRMatrix_IOMethods:SPY]]

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, Msg, UnitNo)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix to display
    CHARACTER(*), INTENT(IN) :: Msg
    !! message written before the matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! unit number to write to; default is the standard output
  END SUBROUTINE obj_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                              Spy@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Plots the sparsity pattern of a sparse matrix to a file
!
! Draws one point for each stored entry of the matrix.
! Columns run along the x axis and rows along the y axis.
! The format of the output file comes from `ext`.
!
! - `"pdf"`, `"svg"`, `"eps"`, `"png"` and `"ps"` write the file
!   `filename` plus the extension. These formats need a build with
!   PLplot support.
! - `"gp"` writes the data file `filename.txt` and the gnuplot script
!   `filename.gp`. Running the script creates `filename.eps`.
!   The data file has one line "column row value" per entry. If the
!   values of `obj` are not allocated, each value is 1.
!
! You can write each extension with or without the leading dot, in
! upper or lower case.
!
! @note
! The routine prints an error and writes no file in these cases:
! `ext` is not in the list above; `ext` needs PLplot but the library
! is built without it; a file cannot be opened. The program does not
! stop.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SPY_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/SPY_test_2.F90)
!   matrix without values, mixed case `ext` and error cases
!
! See also: [[CSRMatrix_IOMethods:Display]]

INTERFACE SPY
  MODULE SUBROUTINE obj_SPY(obj, filename, ext)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix to plot
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file, without extension
    CHARACTER(*), INTENT(IN) :: ext
    !! output format, one of `"pdf"`, `"svg"`, `"eps"`, `"png"`, `"ps"`
    !! and `"gp"`
  END SUBROUTINE obj_SPY
END INTERFACE SPY

!----------------------------------------------------------------------------
!                                                           IMPORT@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Imports a sparse matrix from a Matrix Market file
!
! Opens the file `fileName`, reads the matrix in coordinate (COO)
! format, converts it to CSR format and closes the file.
!
! The matrix property of `obj` follows the symmetry entry in the file
! header:
!
! - `symmetric` gives `"SYM"`;
! - `skew-symmetric` gives `"SKEWSYM"`;
! - any other entry gives `"UNSYM"`.
!
! A symmetric or skew-symmetric file stores one triangle only. The
! routine adds the mirror of each off-diagonal entry, so `obj` holds
! both triangles. For a skew-symmetric file the mirrored value has the
! opposite sign.
!
! The values of the entries depend on the field word of the header:
!
! - `real`: the values in the file;
! - `integer`: the values in the file, converted to real;
! - `pattern`: each entry gets the value 1.
!
! The `complex` field is not supported.
!
! If the routine cannot open or read the file, it writes an error
! message to `stderr` and returns. It leaves `obj` unchanged. This
! happens for a bad header, a `complex` field, a bad entry line, or a
! file with fewer entries than the size line gives.
!
! @note
! Only `matFormat = SPARSE_FMT_COO` (Matrix Market) is supported. For
! any other value the routine writes an error message to `stderr`,
! does not read the file and leaves `obj` unchanged.
! @endnote
!
! The number of rows and columns comes from the size line of the
! file. A matrix can have more columns than rows.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Import_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Import_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/Import_test_3.F90)
! - [test 4](|base|CSRMatrix/examples/Import_test_4.F90)
! - [test 5](|base|CSRMatrix/examples/Import_test_5.F90)
!   unsupported `matFormat`
!
! See also: [[CSRMatrix_IOMethods:Display]]

INTERFACE IMPORT
  MODULE SUBROUTINE obj_Import(obj, fileName, matFormat)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to fill
    CHARACTER(*), INTENT(IN) :: fileName
    !! name of the file to read; the routine opens and closes it
    INTEGER(I4B), INTENT(IN) :: matFormat
    !! format of the data in the file; must be `SPARSE_FMT_COO`
  END SUBROUTINE obj_Import
END INTERFACE IMPORT

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-19
! summary: Deprecated version of `obj_Import`
!
! Reads a matrix from a plain text file and converts it to CSR format.
! The file holds these lines:
!
! 1. a header line to skip;
! 2. a line with the number of rows, columns and nonzero entries;
! 3. one line per nonzero entry, with row, column and value.
!
! The matrix property is not set. Use [[CSRMatrix_IOMethods:IMPORT]]
! instead.
!
! @warning
! After a read error the routine writes a message to `stderr` but
! goes on. The resulting matrix may be wrong.
! @endwarning

INTERFACE
  MODULE SUBROUTINE deprecated_obj_Import(obj, fileName, matFormat)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to fill
    CHARACTER(*), INTENT(IN) :: fileName
    !! name of the file to read; the routine opens and closes it
    INTEGER(I4B), INTENT(IN) :: matFormat
    !! format of the data in the file; it is not used at present
  END SUBROUTINE deprecated_obj_Import
END INTERFACE

END MODULE CSRMatrix_IOMethods

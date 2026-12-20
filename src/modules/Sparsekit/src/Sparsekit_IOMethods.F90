! This program is a part of EASIFEM library
! Copyright (C) 2020-2026  Vikas Sharma, Ph.D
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
! This file is part of the modern Fortran version of SPARSKIT 2, which was
! written by Yousef Saad and others.
! Copyright (C) 2005 the Regents of the University of Minnesota
! SPARSKIT is licensed under the GNU Lesser General Public License,
! version 2.1 or any later version (src/modules/Sparsekit/LICENSE.lgpl2.1).
! Changed in December 2026: rewritten in modern Fortran for EASIFEM.

!> author: Y. Saad
! date: 2026-12-20
! summary: Read, write and plot sparse matrices, and report statistics
!
! The code is in these submodules:
!
! - `Sparsekit_IOMethods@Methods.F90`
! - `Sparsekit_IOMethods@ReportMethods.F90`
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_IOMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CSCDisplayInfo
PUBLIC :: CSCReadHarwellBoeing
PUBLIC :: CSCWriteHarwellBoeing
PUBLIC :: CSRDisplay
PUBLIC :: PlotPostScript
PUBLIC :: PlotPic
PUBLIC :: WriteSMMS
PUBLIC :: CSRReadSMMS
PUBLIC :: CSRReadText
PUBLIC :: CSRWriteText
PUBLIC :: CSRWriteBinary
PUBLIC :: CSRReadBinary

! private helpers
PRIVATE :: GetTrimmedLength

!----------------------------------------------------------------------------
!                                              CSCReadHarwellBoeing@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09
! summary: Read a matrix from a Harwell-Boeing file
!
! Reads a matrix in CSC format from a Harwell-Boeing file. It can also read
! right-hand sides, initial guesses and exact solutions in full storage. The
! matrix must be assembled. The routine does not rewind the file.
!
! With `job = 0`, the routine only reads the sizes and the names. Use this to
! find the sizes of the arrays.
!
! The first character of `guesol` is `G` if there are initial guesses. The
! second one is `X` if there are exact solutions. `rhs` contains all
! right-hand sides, then all initial guesses, then all exact solutions.
!
! Changes:
!
!   - 1989-10-31: Updated by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Read guesses and solutions with the right format
!   - 2026-12-20: Renamed from `readmt`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCReadHarwellBoeing_test_1.F90)
!
! See also: [[CSCWriteHarwellBoeing]], [[CSRToCSC]], [[CSRReadText]]

INTERFACE
  MODULE SUBROUTINE CSCReadHarwellBoeing(nmax, nzmax, job, iounit, a, ja, &
    ia, rhs, nrhs, guesol, nrow, ncol, nnz, title, key, TYPE, ierr)
    INTEGER(I4B), INTENT(IN) :: nmax
    !! largest number of columns that fits in `ia`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! largest number of elements that fits in `a` and `ja`
    INTEGER(I4B), INTENT(INOUT) :: job
    !! 0 for the sizes, 1 for the pattern, and 2 for the matrix.
    !! 3 for the matrix and the right-hand sides.
    !! On return, it is smaller if the file does not contain this data.
    INTEGER(I4B), INTENT(IN) :: iounit
    !! unit of the open file
    REAL(DFP), INTENT(INOUT) :: a(nzmax)
    !! elements of the matrix
    INTEGER(I4B), INTENT(INOUT) :: ja(nzmax)
    !! row indices of the elements in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(nmax + 1)
    !! pointers to the first element of each column
    REAL(DFP), INTENT(INOUT) :: rhs(*)
    !! right-hand sides, initial guesses and exact solutions
    INTEGER(I4B), INTENT(INOUT) :: nrhs
    !! On entry, it is the size of `rhs`.
    !! On return, it is the number of right-hand sides.
    CHARACTER(len=2), INTENT(INOUT) :: guesol
    !! types of the vectors in `rhs`
    INTEGER(I4B), INTENT(INOUT) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(INOUT) :: ncol
    !! number of columns
    INTEGER(I4B), INTENT(INOUT) :: nnz
    !! number of elements in the matrix
    CHARACTER(len=72), INTENT(INOUT) :: title
    !! title of the matrix
    CHARACTER(len=8), INTENT(INOUT) :: key
    !! short name of the matrix
    CHARACTER(len=3), INTENT(INOUT) :: TYPE
    !! type of the matrix, for example `RUA` or `RSA`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! 1 if the matrix has too many columns.
    !! 2 if the matrix has too many elements.
    !! 3 if it has too many columns and elements.
    !! 4 if the right-hand sides are sparse.
    !! 5 if `rhs` is too small.
  END SUBROUTINE CSCReadHarwellBoeing
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSCWriteHarwellBoeing@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09
! summary: Write a matrix to a Harwell-Boeing file
!
! Writes a matrix in CSC format to a Harwell-Boeing file. It can also write
! right-hand sides, initial guesses and exact solutions.
!
! The first character of `guesol` is `G` if there are initial guesses. The
! second one is `X` if there are exact solutions. `rhs` contains all
! right-hand sides, then all initial guesses, then all exact solutions.
!
! `ifmt` selects the format of the real numbers. The value `m` below 100 gives
! `m` digits in the form `D(m+6).m`. The value `100*k + m` gives the form
! `F(k+m+2).m`, with `k` digits before the decimal point.
!
! If the matrix has no elements, the routine writes nothing.
!
! Changes:
!
!   - 1989-10-31: Use the new file format
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Write a valid header if `job` is 1
!   - 2026-12-20: Do not change `ifmt`
!   - 2026-12-20: Renamed from `prtmt`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCWriteHarwellBoeing_test_1.F90)
!
! See also: [[CSCReadHarwellBoeing]], [[CSRWriteText]]

INTERFACE
  MODULE SUBROUTINE CSCWriteHarwellBoeing(nrow, ncol, a, ja, ia, rhs, &
    guesol, title, key, TYPE, ifmt, job, iounit)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns
    REAL(DFP), INTENT(IN) :: a(*)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! row indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each column
    REAL(DFP), INTENT(IN) :: rhs(*)
    !! right-hand sides, initial guesses and exact solutions
    CHARACTER(len=2), INTENT(IN) :: guesol
    !! types of the vectors in `rhs`
    CHARACTER(len=72), INTENT(IN) :: title
    !! title of the matrix
    CHARACTER(len=8), INTENT(IN) :: key
    !! short name of the matrix
    CHARACTER(len=3), INTENT(IN) :: TYPE
    !! type of the matrix, for example `RUA` or `RSA`
    INTEGER(I4B), INTENT(IN) :: ifmt
    !! format of the real numbers
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 for the pattern, 2 for the matrix,
    !! and `k + 2` for the matrix and `k` right-hand sides
    INTEGER(I4B), INTENT(IN) :: iounit
    !! unit of the open file
  END SUBROUTINE CSCWriteHarwellBoeing
END INTERFACE

!----------------------------------------------------------------------------
!                                                        CSRDisplay@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Print some rows of a sparse matrix
!
! Prints the rows `i1` to `i2` of a matrix in CSR format. For a matrix in CSC
! format, it prints columns. The output is for people. It has few digits for
! each element, and the format comes from `Display`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Print large row and column numbers
!   - 2026-12-20: Renamed from `dump`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRDisplay_test_1.F90)
!
! See also: [[WriteSMMS]], [[CSCWriteHarwellBoeing]]

INTERFACE
  MODULE SUBROUTINE CSRDisplay(i1, i2, values, a, ja, ia, iout)
    INTEGER(I4B), INTENT(IN) :: i1
    !! first row
    INTEGER(I4B), INTENT(IN) :: i2
    !! last row
    LOGICAL(LGT), INTENT(IN) :: values
    !! `.FALSE.` to print only the pattern
    REAL(DFP), INTENT(IN) :: a(*)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit for the output
  END SUBROUTINE CSRDisplay
END INTERFACE

!----------------------------------------------------------------------------
!                                                    PlotPostScript@IOMethods
!----------------------------------------------------------------------------

!> author: Loris Renggli and Y. Saad
! date: 1991-12
! summary: Plot the pattern of a sparse matrix in PostScript
!
! Writes a PostScript file with a plot of the nonzero pattern. The routine can
! also draw separation lines between blocks, and a title.
!
! For a matrix in MSR format, pass the index array of the matrix as `ja` and
! as `ia`. The plot then always contains the diagonal.
!
! The unit `cm` uses the European paper size, and `in` the American one. This
! changes the position of the plot on the page.
!
! Changes:
!
!   - 1992-06-24: Add separation lines and the MSR format
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Accept an empty title, and any character in it
!   - 2026-12-20: Renamed from `pspltm`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PlotPostScript_test_1.F90)
!
! See also: [[PlotPic]]

INTERFACE
  MODULE SUBROUTINE PlotPostScript(nrow, ncol, mode, ja, ia, title, ptitle, &
    plotsize, munt, nlines, lines, iunt)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns
    INTEGER(I4B), INTENT(IN) :: mode
    !! 0 for CSR, 1 for CSC, 2 for MSR
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column indices of the elements, or row indices for CSC
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each row or column
    CHARACTER(len=*), INTENT(IN) :: title
    !! title of the plot. A blank gives no title.
    INTEGER(I4B), INTENT(IN) :: ptitle
    !! 0 for a title under the plot, and another value for above
    REAL, INTENT(IN) :: plotsize
    !! size of the plot, in units of `munt`
    CHARACTER(len=2), INTENT(IN) :: munt
    !! unit of `plotsize`, `cm` or `in`
    INTEGER(I4B), INTENT(IN) :: nlines
    !! number of separation lines
    INTEGER(I4B), INTENT(IN) :: lines(nlines)
    !! Each line is after the row and the column with this number.
    INTEGER(I4B), INTENT(IN) :: iunt
    !! unit of the open file
  END SUBROUTINE PlotPostScript
END INTERFACE

!----------------------------------------------------------------------------
!                                                           PlotPic@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09
! summary: Plot the pattern of a sparse matrix in pic
!
! Writes a file for the program `pic` with a plot of the nonzero pattern. The
! file has one line for each element, so use it only for small matrices.
!
! The last digit of `job` is 1 for a plot of 5 inches, and 0 for 7 inches. The
! first digit is 1 to add a caption. The caption contains the names, the sizes
! and the number of elements.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Accept a matrix with one row and one column
!   - 2026-12-20: Renamed from `pltmt`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PlotPic_test_1.F90)
!
! See also: [[PlotPostScript]]

INTERFACE
  MODULE SUBROUTINE PlotPic(nrow, ncol, mode, ja, ia, title, key, TYPE, job, &
    iounit)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns
    INTEGER(I4B), INTENT(IN) :: mode
    !! 0 for CSR, 1 for CSC
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column indices of the elements, or row indices for CSC
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each row or column
    CHARACTER(len=72), INTENT(IN) :: title
    !! title of the matrix
    CHARACTER(len=8), INTENT(IN) :: key
    !! short name of the matrix
    CHARACTER(len=3), INTENT(IN) :: TYPE
    !! type of the matrix, for example `RUA` or `RSA`
    INTEGER(I4B), INTENT(IN) :: job
    !! options, one of 0, 1, 10 and 11
    INTEGER(I4B), INTENT(IN) :: iounit
    !! unit of the open file
  END SUBROUTINE PlotPic
END INTERFACE

!----------------------------------------------------------------------------
!                                                         WriteSMMS@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Write a matrix in the coordinate format of SMMS
!
! Writes the rows `first` to `last` of a matrix in coordinate format. The
! first line of the file is `n`. Each other line has a row index, a column
! index and an element. [[CSRReadSMMS]] can read the file.
!
! The last digit of `mode` is 0 for a matrix stored by rows, and 1 for a
! matrix stored by columns. The digit before is 0 for CSR, and 1 for MSR. For
! MSR, pass the index array of the matrix as `ja` and as `ia`.
!
! The elements have 17 digits, so [[CSRReadSMMS]] gives the same numbers. If
! the matrix is stored by columns, the lines are not in the order that
! [[CSRReadSMMS]] needs.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Use more space for the indices, and 17 digits
!   - 2026-12-20: Renamed from `smms`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/WriteSMMS_test_1.F90)
!
! See also: [[CSRReadSMMS]], [[CSRWriteText]], [[CSRDisplay]]

INTERFACE
  MODULE SUBROUTINE WriteSMMS(n, first, last, mode, a, ja, ia, iout)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows, or of columns if stored by columns
    INTEGER(I4B), INTENT(IN) :: first
    !! first row or column
    INTEGER(I4B), INTENT(IN) :: last
    !! last row or column
    INTEGER(I4B), INTENT(IN) :: mode
    !! storage of the matrix
    REAL(DFP), INTENT(IN) :: a(*)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column indices, or row indices if stored by columns
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each row or column
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit of the open file
  END SUBROUTINE WriteSMMS
END INTERFACE

!----------------------------------------------------------------------------
!                                                       CSRReadSMMS@IOMethods
!----------------------------------------------------------------------------

!> author: Kesheng Wu
! date: 1991-10-21
! summary: Read a matrix in the coordinate format of SMMS
!
! Reads a square matrix in coordinate format, and stores it in CSR format. The
! first line of the file is `n`. Each other line has a row index, a column
! index and an element. The row indices must be in increasing order. The
! routine rewinds the file first.
!
! `n` is 0 after an error. If the matrix has too many elements, the routine
! reads the first `nzmax` of them. Then `nnz` is the number of elements in the
! file.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Accept empty rows at the end
!   - 2026-12-20: `nzmax` can be the exact number of elements
!   - 2026-12-20: Report a row index that is too large
!   - 2026-12-20: Renamed from `readsm`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRReadSMMS_test_1.F90)
!
! See also: [[WriteSMMS]], [[CSRReadText]], [[COOToCSR]]

INTERFACE
  MODULE SUBROUTINE CSRReadSMMS(nmax, nzmax, n, nnz, ia, ja, a, iout, ierr)
    INTEGER(I4B), INTENT(IN) :: nmax
    !! largest number of rows that fits in `ia`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `a` and `ja`
    INTEGER(I4B), INTENT(INOUT) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(OUT) :: nnz
    !! number of elements
    INTEGER(I4B), INTENT(INOUT) :: ia(nmax + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(INOUT) :: ja(nzmax)
    !! column indices of the elements in `a`
    REAL(DFP), INTENT(INOUT) :: a(nzmax)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit of the open file
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! 1 if the file cannot be read.
    !! 2 if the file is empty.
    !! 3 if `n` is not positive, or too large.
    !! 4 if there are no elements, or too many.
    !! 5 if the rows are not in increasing order.
    !! 6 if a row index is larger than `n`.
  END SUBROUTINE CSRReadSMMS
END INTERFACE

!----------------------------------------------------------------------------
!                                                       CSRReadText@IOMethods
!----------------------------------------------------------------------------

!> author: Kesheng Wu
! date: 1991-10-21
! summary: Read a CSR matrix from a simple text file
!
! Reads a square matrix in CSR format from a text file. The file contains `n`,
! `ia`, `ja` and `a`, in this order. Each of them starts on a new line, with
! spaces between the numbers. [[CSRWriteText]] writes such a file. The routine
! rewinds the file first.
!
! `n` is 0 after an error. If the matrix has too many elements, `nnz` is the
! size that the arrays need.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `readsk`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRReadText_test_1.F90)
!
! See also: [[CSRWriteText]], [[CSRReadBinary]], [[CSCReadHarwellBoeing]]

INTERFACE
  MODULE SUBROUTINE CSRReadText(nmax, nzmax, n, nnz, a, ja, ia, iounit, ierr)
    INTEGER(I4B), INTENT(IN) :: nmax
    !! largest number of rows that fits in `ia`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `a` and `ja`
    INTEGER(I4B), INTENT(INOUT) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(INOUT) :: nnz
    !! number of elements
    REAL(DFP), INTENT(INOUT) :: a(nzmax)
    !! elements of the matrix
    INTEGER(I4B), INTENT(INOUT) :: ja(nzmax)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(nmax + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: iounit
    !! unit of the open file
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! 1 if the file cannot be read.
    !! 2 if the file is too short.
    !! 3 if `n` is not positive, or too large.
    !! 4 if there are no elements, or too many.
  END SUBROUTINE CSRReadText
END INTERFACE

!----------------------------------------------------------------------------
!                                                      CSRWriteText@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Write a CSR matrix to a simple text file
!
! Writes a square matrix in CSR format to a text file. The file contains `n`,
! `ia`, `ja` and `a`. [[CSRReadText]] can read it.
!
! `ifmt` selects the format of the real numbers. The value `m` below 100 gives
! `m` digits in the form `D(m+8).m`. The value `100*k + m` gives the form
! `F(k+m+3).m`, with `k` digits before the decimal point.
!
! If the routine cannot write to the file, it prints the matrix to the
! standard output.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Write a space before negative numbers
!   - 2026-12-20: Accept a matrix without elements
!   - 2026-12-20: Report a file that is not open for writing in `ierr`
!   - 2026-12-20: Do not print a line to the standard output
!   - 2026-12-20: Do not change `ifmt`
!   - 2026-12-20: Renamed from `skit`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRWriteText_test_1.F90)
!
! See also: [[CSRReadText]], [[CSRWriteBinary]], [[CSCWriteHarwellBoeing]]

INTERFACE
  MODULE SUBROUTINE CSRWriteText(n, a, ja, ia, ifmt, iounit, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    REAL(DFP), INTENT(IN) :: a(*)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: ifmt
    !! format of the real numbers
    INTEGER(I4B), INTENT(IN) :: iounit
    !! unit of the open file
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! 1 if the routine cannot write to the file.
  END SUBROUTINE CSRWriteText
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSRWriteBinary@IOMethods
!----------------------------------------------------------------------------

!> author: Kesheng Wu
! date: 1991-10-21
! summary: Write a CSR matrix to a binary file
!
! Writes a square matrix in CSR format to an unformatted file.
! [[CSRReadBinary]] can read it. The numbers keep all their digits. `ia(1)`
! must be 1.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `prtunf`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRWriteBinary_test_1.F90)
!
! See also: [[CSRReadBinary]], [[CSRWriteText]]

INTERFACE
  MODULE SUBROUTINE CSRWriteBinary(n, a, ja, ia, iout, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    REAL(DFP), INTENT(IN) :: a(*)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit of the open unformatted file
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! 1 if the routine cannot write to the file.
  END SUBROUTINE CSRWriteBinary
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRReadBinary@IOMethods
!----------------------------------------------------------------------------

!> author: Kesheng Wu
! date: 1991-10-21
! summary: Read a CSR matrix from a binary file
!
! Reads a square matrix in CSR format from an unformatted file of
! [[CSRWriteBinary]]. The routine rewinds the file first.
!
! `n` is 0 after an error. If the matrix has too many elements, `nnz` is the
! size that the arrays need. A matrix without elements gives the error 4.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `readunf`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRReadBinary_test_1.F90)
!
! See also: [[CSRWriteBinary]], [[CSRReadText]]

INTERFACE
  MODULE SUBROUTINE CSRReadBinary(nmax, nzmax, n, nnz, a, ja, ia, iounit, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: nmax
    !! largest number of rows that fits in `ia`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `a` and `ja`
    INTEGER(I4B), INTENT(INOUT) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(INOUT) :: nnz
    !! number of elements
    REAL(DFP), INTENT(INOUT) :: a(nzmax)
    !! elements of the matrix
    INTEGER(I4B), INTENT(INOUT) :: ja(nzmax)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(nmax + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(IN) :: iounit
    !! unit of the open unformatted file
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success.
    !! 1 if the file cannot be read.
    !! 2 if the file is too short.
    !! 3 if `n` is not positive, or too large.
    !! 4 if there are no elements, or too many.
  END SUBROUTINE CSRReadBinary
END INTERFACE

INTERFACE
  MODULE INTEGER(I4B) FUNCTION GetTrimmedLength(s)
    IMPLICIT NONE
    CHARACTER(len=*), INTENT(IN) :: s
  END FUNCTION GetTrimmedLength
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSCDisplayInfo@IOMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-20
! summary: Write a report about a sparse matrix
!
! Computes statistics of a square matrix in CSC format, and writes them to a
! unit.
!
! The report contains these results.
!
! - the title, the key and the type of the matrix
! - the number of elements, also in each triangle and on the diagonal
! - the average, largest and smallest number of elements in a column or row
! - the number of empty columns and rows
! - the number of elements with a matching element in the transposed matrix
! - the average distance of the elements from the diagonal
! - the Frobenius norms of the matrix, and of its symmetric and
!   nonsymmetric parts
! - the largest element
! - the percentages of weakly diagonally dominant rows and columns
! - the bandwidths, and the size in skyline storage
! - the width of the bands with 90 and 80 percent of the elements
! - up to ten diagonals with the most elements
! - the block size, if the matrix has dense square blocks
!
! The second character of `type` gives the symmetry. `S` is a symmetric
! matrix, and `Z` is a skew-symmetric matrix. For these types, the arrays must
! only contain the lower triangle. Some results then describe only this
! triangle:
!
! - the number of elements, and the average number per column
! - the distances from the diagonal
! - the bandwidths and the diagonals
! - the block size
!
! On return, the row indices of each column are in increasing order.
!
! Changes:
!
!   - 1989-11-01: Use the CSC format and the symmetry
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Correct the lower and upper bandwidths
!   - 2026-12-20: Correct the sign of the diagonal offsets
!   - 2026-12-20: Correct the messages about triangular matrices
!   - 2026-12-20: Do not use `a` and `ao` if `valued` is `.FALSE.`
!   - 2026-12-20: Give percentages of the diagonally dominant rows and columns
!   - 2026-12-20: Correct the norms of the parts of a skew-symmetric matrix
!   - 2026-12-20: Use a wider line for large offsets
!   - 2026-12-20: Renamed from `dinfo1`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCDisplayInfo_test_1.F90)
!
! See also: [[CSRGetBandwidth]], [[GetImportantDiagonals]],
! [[CSRGetSymmetry]], [[CSCGetRowColumnLengths]], [[CSRGetBlockSize]]

INTERFACE
  MODULE SUBROUTINE CSCDisplayInfo(n, iout, a, ja, ia, valued, title, key, &
    TYPE, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit for the report
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! elements of the matrix.
    !! It can be a dummy array if `valued` is `.FALSE.`.
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! row indices of the elements
    INTEGER(I4B), INTENT(INOUT) :: ia(n + 1)
    !! pointers to the first element of each column. `ia(1)` must be 1.
    LOGICAL(LGT), INTENT(IN) :: valued
    !! `.TRUE.` if `a` has the elements, and `.FALSE.` if only the pattern is
    !! known
    CHARACTER(len=72), INTENT(IN) :: title
    !! title of the matrix
    CHARACTER(len=8), INTENT(IN) :: key
    !! key of the matrix
    CHARACTER(len=3), INTENT(IN) :: TYPE
    !! Harwell-Boeing type of the matrix, for example `RUA` or `RSA`
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! real work array with as many elements as `a`.
    !! It can be a dummy array if `valued` is `.FALSE.`.
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! integer work array. Its size is the larger one of
    !! `2*n + 1` and the number of elements.
    INTEGER(I4B), INTENT(INOUT) :: iao(n + 1)
    !! integer work array
  END SUBROUTINE CSCDisplayInfo
END INTERFACE

END MODULE Sparsekit_IOMethods

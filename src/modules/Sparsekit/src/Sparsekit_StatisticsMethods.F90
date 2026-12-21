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
! summary: Information on a sparse matrix
!
! The code is in the submodule `Sparsekit_StatisticsMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_StatisticsMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRGetBandwidth
PUBLIC :: CSCGetRowColumnLengths
PUBLIC :: CSCGetDiagonalDominance
PUBLIC :: CSRGetFrobeniusNorm
PUBLIC :: CSRGetSymmetry
PUBLIC :: CSRGetDiagonalDistance
PUBLIC :: CSCGetSkylineSize
PUBLIC :: CSRGetDiagonalCounts
PUBLIC :: CSRGetBandPart
PUBLIC :: GetImportantDiagonals
PUBLIC :: CSCGetTriangleCounts
PUBLIC :: CSCGetAverageColumnLength
PUBLIC :: VBRDisplayInfo

!----------------------------------------------------------------------------
!                                           CSRGetBandwidth@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Compute the bandwidths of a sparse matrix
!
! Computes the lower, upper, maximum and average bandwidths of a square matrix
! in CSR format.
!
! A row has the width `jmax - jmin + 1`. Here `jmin` and `jmax` are its
! smallest and largest column index. An empty row has the width 0. `iband` is
! the largest width, and `bndav` is the average.
!
! `ml` and `mu` can be negative. If `ml` is negative, all elements are above
! the main diagonal.
!
! If the matrix is in CSC format, the routine exchanges `ml` and `mu`. The
! widths then belong to the columns.
!
! Changes:
!
!   - 2001-07-12: Bug fix by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept empty rows, and indices in any order
!   - 2026-12-20: Renamed from `bandwidth`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetBandwidth_test_1.F90)
!
! See also: [[CSRGetLowerUpperBandwidth]], [[CSRGetBandPart]],
! [[CSRGetDiagonalCounts]]

INTERFACE
  MODULE SUBROUTINE CSRGetBandwidth(n, ja, ia, ml, mu, iband, bndav)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: ml
    !! lower bandwidth, the largest `i - j` of an element
    INTEGER(I4B), INTENT(OUT) :: mu
    !! upper bandwidth, the largest `j - i` of an element
    INTEGER(I4B), INTENT(OUT) :: iband
    !! largest width of a row
    REAL(DFP), INTENT(OUT) :: bndav
    !! average width of the rows
  END SUBROUTINE CSRGetBandwidth
END INTERFACE

!----------------------------------------------------------------------------
!                                    CSCGetRowColumnLengths@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the lengths of the rows and columns
!
! Finds the largest and smallest number of elements in a column and in a row.
! It also counts the empty columns and rows. The matrix is in CSC format. The
! routine also needs the row pointers of the same matrix. [[CSRToCSC]]
! computes them.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Count complete rows if `sym` is `.TRUE.`
!   - 2026-12-20: Renamed from `nonz`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCGetRowColumnLengths_test_1.F90)
!
! See also: [[CSCGetAverageColumnLength]], [[CSCGetTriangleCounts]],
! [[CSRToCSC]]

INTERFACE
  MODULE SUBROUTINE CSCGetRowColumnLengths(n, sym, ja, ia, iao, nzmaxc, &
    nzminc, nzmaxr, nzminr, nzcol, nzrow)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the matrix is symmetric, and only one triangle is stored
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! row indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each column
    INTEGER(I4B), INTENT(IN) :: iao(n + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nzmaxc
    !! largest number of elements in a column
    INTEGER(I4B), INTENT(OUT) :: nzminc
    !! smallest number of elements in a column
    INTEGER(I4B), INTENT(OUT) :: nzmaxr
    !! largest number of elements in a row
    INTEGER(I4B), INTENT(OUT) :: nzminr
    !! smallest number of elements in a row
    INTEGER(I4B), INTENT(OUT) :: nzcol
    !! number of empty columns
    INTEGER(I4B), INTENT(OUT) :: nzrow
    !! number of empty rows
  END SUBROUTINE CSCGetRowColumnLengths
END INTERFACE

!----------------------------------------------------------------------------
!                                   CSCGetDiagonalDominance@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Count the diagonally dominant rows and columns
!
! Computes the fraction of columns and rows that are weakly diagonally
! dominant. In such a row, the diagonal element is not smaller than the sum of
! the other elements. The routine uses absolute values.
!
! The matrix is in CSC format. The routine also needs the same matrix in CSR
! format. [[CSRToCSC]] computes it. The results are from 0 to 1. They are 0 if
! `valued` is `.FALSE.`.
!
! Changes:
!
!   - 2001-03-27: Use real numbers for the counts
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Use complete rows if `sym` is `.TRUE.`
!   - 2026-12-20: Renamed from `diag_domi`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCGetDiagonalDominance_test_1.F90)
!
! See also: [[CSRToCSC]], [[CSRGetDiagonal]]

INTERFACE
  MODULE SUBROUTINE CSCGetDiagonalDominance(n, sym, valued, a, ja, ia, ao, &
    jao, iao, ddomc, ddomr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the matrix is symmetric, and only one triangle is stored
    LOGICAL(LGT), INTENT(IN) :: valued
    !! `.FALSE.` if only the pattern of the matrix is given.
    !! The routine does not use `a` and `ao` then.
    REAL(DFP), INTENT(IN) :: a(:)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! row indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each column
    REAL(DFP), INTENT(IN) :: ao(:)
    !! elements of the matrix, row by row
    INTEGER(I4B), INTENT(IN) :: jao(:)
    !! column indices of the elements in `ao`
    INTEGER(I4B), INTENT(IN) :: iao(n + 1)
    !! pointers to the first element of each row
    REAL(DFP), INTENT(OUT) :: ddomc
    !! fraction of diagonally dominant columns
    REAL(DFP), INTENT(OUT) :: ddomr
    !! fraction of diagonally dominant rows
  END SUBROUTINE CSCGetDiagonalDominance
END INTERFACE

!----------------------------------------------------------------------------
!                                       CSRGetFrobeniusNorm@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Compute the Frobenius norm of a sparse matrix
!
! Computes the Frobenius norm of a square matrix. The matrix can be in CSR or
! CSC format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `frobnorm`
!
! Formula:
!   $$ \Vert A \Vert_F = \sqrt{\sum_{i,j} a_{ij}^2} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetFrobeniusNorm_test_1.F90)
!
! See also: [[CSRGetSymmetry]], [[CSRGetRowNorms]], [[CSRGetColumnNorms]]

INTERFACE
  MODULE SUBROUTINE CSRGetFrobeniusNorm(n, sym, a, ja, ia, fnorm)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the matrix is symmetric, and only one triangle is stored
    REAL(DFP), INTENT(IN) :: a(:)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row
    REAL(DFP), INTENT(OUT) :: fnorm
    !! Frobenius norm of the matrix
  END SUBROUTINE CSRGetFrobeniusNorm
END INTERFACE

!----------------------------------------------------------------------------
!                                            CSRGetSymmetry@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Measure the symmetry of a sparse matrix
!
! Computes the Frobenius norms of the symmetric and the nonsymmetric part of a
! square matrix. It also counts the elements `a(i,j)` with a stored element
! `a(j,i)`. The matrix can be in CSR or CSC format.
!
! The routine also returns the transposed matrix.
!
! If `sym` is `.TRUE.`, `fan` is 0, and `imatch` is the number of stored
! elements.
!
! @warning
! The column indices of each row must be in increasing order.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Compute `av` in double precision
!   - 2026-12-19: Return `av = 1` for a matrix without elements
!   - 2026-12-20: Renamed from `ansym`
!
! Formula:
!   $$ A_s = \frac{1}{2} (A + A^T), \quad A_n = \frac{1}{2} (A - A^T) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetSymmetry_test_1.F90)
!
! See also: [[CSRGetFrobeniusNorm]], [[CSRToCSC]]

INTERFACE
  MODULE SUBROUTINE CSRGetSymmetry(n, sym, a, ja, ia, ao, jao, iao, imatch, &
    av, fas, fan)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the matrix is symmetric, and only one triangle is stored
    REAL(DFP), INTENT(IN) :: a(:)
    !! elements of the matrix
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! elements of the transposed matrix
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column indices of the transposed matrix
    INTEGER(I4B), INTENT(INOUT) :: iao(n + 1)
    !! row pointers of the transposed matrix
    INTEGER(I4B), INTENT(OUT) :: imatch
    !! number of elements with a matching element
    REAL(DFP), INTENT(OUT) :: av
    !! `imatch` divided by the number of elements.
    !! It is 1 if the pattern is symmetric.
    REAL(DFP), INTENT(OUT) :: fas
    !! Frobenius norm of the symmetric part
    REAL(DFP), INTENT(OUT) :: fan
    !! Frobenius norm of the nonsymmetric part
  END SUBROUTINE CSRGetSymmetry
END INTERFACE

!----------------------------------------------------------------------------
!                                    CSRGetDiagonalDistance@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Compute the average distance from the diagonal
!
! Computes the average distance of the elements from the main diagonal, and
! its standard deviation. The distance of `a(i,j)` is `ABS(i - j)`. The matrix
! can be in CSR or CSC format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Return 0 for a matrix without elements
!   - 2026-12-20: Renamed from `distaij`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetDiagonalDistance_test_1.F90)
!
! See also: [[CSRGetBandwidth]], [[CSRGetDiagonalCounts]]

INTERFACE
  MODULE SUBROUTINE CSRGetDiagonalDistance(n, nnz, ja, ia, dist, std)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: nnz
    !! number of elements in the matrix
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row
    REAL(DFP), INTENT(OUT) :: dist
    !! average distance from the main diagonal
    REAL(DFP), INTENT(OUT) :: std
    !! standard deviation of the distance
  END SUBROUTINE CSRGetDiagonalDistance
END INTERFACE

!----------------------------------------------------------------------------
!                                         CSCGetSkylineSize@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Count the elements in skyline storage
!
! Computes the number of elements that skyline storage needs for a square
! matrix. A row of the lower part starts at its first element, and ends at the
! diagonal. A column of the upper part also does.
!
! The routine needs the pattern of the matrix in CSC and in CSR format. If
! `sym` is `.TRUE.`, it only uses `jao` and `iao`, and counts the lower part.
! They must then describe the lower triangle.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Accept empty rows and columns, and indices in any order
!   - 2026-12-19: Correct the result for rows that start after the diagonal
!   - 2026-12-20: Renamed from `skyline`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCGetSkylineSize_test_1.F90)
!
! See also: [[CSRToSSK]], [[CSRGetBandwidth]], [[CSRToCSC]]

INTERFACE
  MODULE SUBROUTINE CSCGetSkylineSize(n, sym, ja, ia, jao, iao, nsky)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    LOGICAL(LGT), INTENT(IN) :: sym
    !! `.TRUE.` if the matrix is symmetric, and only one triangle is stored
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! row indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each column
    INTEGER(I4B), INTENT(IN) :: jao(:)
    !! column indices of the elements, row by row
    INTEGER(I4B), INTENT(IN) :: iao(n + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: nsky
    !! number of elements in skyline storage
  END SUBROUTINE CSCGetSkylineSize
END INTERFACE

!----------------------------------------------------------------------------
!                                      CSRGetDiagonalCounts@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Count the elements on each diagonal
!
! Counts the elements on each diagonal of a matrix in CSR format. `dist(k)` is
! the number of elements with the offset `k - nrow`. The offset of `a(i,j)` is
! `j - i`.
!
! For a square matrix in CSC format, the sign of the offsets changes.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `distdiag`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetDiagonalCounts_test_1.F90)
!
! See also: [[CSRGetDiagonalInfo]], [[CSRGetBandPart]],
! [[GetImportantDiagonals]]

INTERFACE
  MODULE SUBROUTINE CSRGetDiagonalCounts(nrow, ncol, ja, ia, dist)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! pointers to the first element of each row
    INTEGER(I4B), INTENT(OUT) :: dist(:)
    !! number of elements on each of the `nrow + ncol - 1` diagonals
  END SUBROUTINE CSRGetDiagonalCounts
END INTERFACE

!----------------------------------------------------------------------------
!                                            CSRGetBandPart@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the band with a given part of the elements
!
! Finds a band around the main diagonal of a square matrix. The band has
! `band` diagonals on each side of the main diagonal. Its width is
! `2*band + 1`.
!
! `band` is the smallest value for which the band holds at least `nper`
! percent of the elements.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Return a band that holds at least `nper` percent
!   - 2026-12-19: Accept `nper = 100`
!   - 2026-12-19: Avoid an integer overflow for large matrices
!   - 2026-12-20: Renamed from `bandpart`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetBandPart_test_1.F90)
!
! See also: [[CSRGetDiagonalCounts]], [[CSRGetBandwidth]]

INTERFACE
  MODULE SUBROUTINE CSRGetBandPart(n, ia, dist, nper, band)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each row.
    !! The routine only uses them to count the elements.
    INTEGER(I4B), INTENT(IN) :: dist(:)
    !! number of elements on each diagonal, from [[CSRGetDiagonalCounts]]
    INTEGER(I4B), INTENT(IN) :: nper
    !! percentage of the elements, at most 100
    INTEGER(I4B), INTENT(OUT) :: band
    !! number of diagonals on each side of the main diagonal
  END SUBROUTINE CSRGetBandPart
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetImportantDiagonals@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the most important diagonals
!
! Finds the diagonals with the most elements in a square matrix. It returns up
! to 10 diagonals in decreasing order. Each of them holds at least `ipar1`
! percent of the elements.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Do not return empty diagonals
!   - 2026-12-19: Avoid an integer overflow for large matrices
!   - 2026-12-19: Compute `dcount` in double precision
!   - 2026-12-20: Renamed from `n_imp_diag`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/GetImportantDiagonals_test_1.F90)
!
! See also: [[CSRGetDiagonalCounts]], [[CSRGetDiagonalInfo]]

INTERFACE
  MODULE SUBROUTINE GetImportantDiagonals(n, nnz, dist, ipar1, ndiag, ioff, &
    dcount)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: nnz
    !! number of elements in the matrix
    INTEGER(I4B), INTENT(INOUT) :: dist(:)
    !! On entry, it is the number of elements on each diagonal, from
    !! [[CSRGetDiagonalCounts]].
    !! On return, the values of the selected diagonals are negative.
    INTEGER(I4B), INTENT(IN) :: ipar1
    !! smallest percentage of the elements on a selected diagonal
    INTEGER(I4B), INTENT(OUT) :: ndiag
    !! number of selected diagonals, at most 10
    INTEGER(I4B), INTENT(INOUT) :: ioff(:)
    !! offsets of the selected diagonals
    REAL(DFP), INTENT(INOUT) :: dcount(:)
    !! percentage of the elements on the diagonals up to this one
  END SUBROUTINE GetImportantDiagonals
END INTERFACE

!----------------------------------------------------------------------------
!                                      CSCGetTriangleCounts@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Count the elements of the triangular parts
!
! Counts the elements in the strict lower part, in the strict upper part, and
! on the main diagonal. The matrix is square and in CSC format.
!
! If the matrix is in CSR format, the routine exchanges `nlower` and `nupper`.
! `ia(1)` must be 1.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `nonz_lud`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCGetTriangleCounts_test_1.F90)
!
! See also: [[CSCGetRowColumnLengths]], [[CSRGetLower]], [[CSRGetUpper]]

INTERFACE
  MODULE SUBROUTINE CSCGetTriangleCounts(n, ja, ia, nlower, nupper, ndiag)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! row indices of the elements
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each column
    INTEGER(I4B), INTENT(OUT) :: nlower
    !! number of elements in the strict lower part
    INTEGER(I4B), INTENT(OUT) :: nupper
    !! number of elements in the strict upper part
    INTEGER(I4B), INTENT(OUT) :: ndiag
    !! number of elements on the main diagonal
  END SUBROUTINE CSCGetTriangleCounts
END INTERFACE

!----------------------------------------------------------------------------
!                                 CSCGetAverageColumnLength@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Compute the average number of elements per column
!
! Computes the average number of elements in a column, and its standard
! deviation. The matrix is in CSC format. For a matrix in CSR format, the
! results belong to the rows.
!
! If only one triangle is stored, the results only count this triangle.
! `ia(1)` must be 1.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Compute the results in double precision
!   - 2026-12-20: Renamed from `avnz_col`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCGetAverageColumnLength_test_1.F90)
!
! See also: [[CSCGetRowColumnLengths]], [[CSCGetTriangleCounts]]

INTERFACE
  MODULE SUBROUTINE CSCGetAverageColumnLength(n, ia, av, st)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of columns
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! pointers to the first element of each column
    REAL(DFP), INTENT(OUT) :: av
    !! average number of elements in a column
    REAL(DFP), INTENT(OUT) :: st
    !! standard deviation of this number
  END SUBROUTINE CSCGetAverageColumnLength
END INTERFACE

!----------------------------------------------------------------------------
!                                            VBRDisplayInfo@StatisticsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Print information on a matrix in VBR format
!
! Writes a short report on a matrix in VBR format to a unit. The report
! contains the number of rows, elements and blocks. It also contains the
! largest block sizes, and how often they occur. It lists at most 10 sizes.
!
! If the matrix is square, the block sizes belong to a partition that fits the
! rows and the columns. Otherwise they belong to the block rows.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Declare the correct size of `iwk`
!   - 2026-12-19: Report the number of block sizes if it is larger than 10
!   - 2026-12-20: Renamed from `vbrinfo`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/VBRDisplayInfo_test_1.F90)
!
! See also: [[CSRToVBR]], [[MergeBlockPartitions]]

INTERFACE
  MODULE SUBROUTINE VBRDisplayInfo(nr, nc, kvstr, kvstc, ia, ka, iwk, iout)
    INTEGER(I4B), INTENT(IN) :: nr
    !! number of block rows
    INTEGER(I4B), INTENT(IN) :: nc
    !! number of block columns
    INTEGER(I4B), INTENT(IN) :: kvstr(nr + 1)
    !! first row of each block row
    INTEGER(I4B), INTENT(IN) :: kvstc(nc + 1)
    !! first column of each block column
    INTEGER(I4B), INTENT(IN) :: ia(nr + 1)
    !! pointers to the first block of each block row
    INTEGER(I4B), INTENT(IN) :: ka(:)
    !! pointers to the first element of each block
    INTEGER(I4B), INTENT(INOUT) :: iwk(nr + nc + 1 + kvstr(nr + 1))
    !! integer work array
    INTEGER(I4B), INTENT(IN) :: iout
    !! unit for the output
  END SUBROUTINE VBRDisplayInfo
END INTERFACE

END MODULE Sparsekit_StatisticsMethods

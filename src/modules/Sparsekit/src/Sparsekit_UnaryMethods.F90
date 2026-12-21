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
! summary: Operations on one sparse matrix
!
! The code is in the submodule `Sparsekit_UnaryMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_UnaryMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRGetSubmatrix
PUBLIC :: CSRFilter
PUBLIC :: MSRFilter
PUBLIC :: CSRSort
PUBLIC :: CSRCleanUp
PUBLIC :: CSRCopy
PUBLIC :: MSRCopy
PUBLIC :: CSRGetElement
PUBLIC :: CSRGetDiagonal
PUBLIC :: CSRGetDiagonal2
PUBLIC :: CSRTransposeInPlace
PUBLIC :: CSRGetLower
PUBLIC :: CSRGetUpper
PUBLIC :: CSRGetLowerLevels
PUBLIC :: CSRApplyMask
PUBLIC :: CSRPermuteRows
PUBLIC :: CSRPermuteColumns
PUBLIC :: CSRPermute
PUBLIC :: CSRGetRowsAt
PUBLIC :: CSRGetRowsPermuteColumns
PUBLIC :: MSRPermute
PUBLIC :: PermuteRealVector
PUBLIC :: PermuteIntVector
PUBLIC :: CSRGetRowMaxAbs
PUBLIC :: CSRGetDiagonalPositions
PUBLIC :: CSRDivideRows
PUBLIC :: CSRSplitBlockDiagonal
PUBLIC :: CSRGetLowerUpperBandwidth
PUBLIC :: CSRGetBlockSize
PUBLIC :: CSRGetDiagonalInfo
PUBLIC :: CSRMatMulCount
PUBLIC :: CSRAddCount
PUBLIC :: CSRGetRowNorms
PUBLIC :: CSRGetColumnNorms
PUBLIC :: CSRNormalizeRows
PUBLIC :: CSRNormalizeColumns
PUBLIC :: CSRAddBlock
PUBLIC :: CSRGetUpperStart
PUBLIC :: CSRGetRows
PUBLIC :: CSRGetBlockRows
PUBLIC :: CSRGetBlockColumns
PUBLIC :: MergeBlockPartitions

! private helpers
PRIVATE :: CSRCheckBlockSize

!----------------------------------------------------------------------------
!                                                CSRGetSubmatrix@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Extract a block of a sparse matrix
!
! Copies the block `A(i1:i2, j1:j2)` to a new matrix. Its rows and columns are
! numbered from 1. The routine does not check the range of the four indices.
!
! If `nr` or `nc` is less than 1, the routine returns without a matrix.
!
! `ao`, `jao` and `iao` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `submat`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetSubmatrix_test_1.F90)
!
! See also: [[CSRGetLower]], [[CSRGetUpper]], [[CSRGetRows]], [[CSRApplyMask]]

INTERFACE
  MODULE SUBROUTINE CSRGetSubmatrix(job, i1, i2, j1, j2, a, ja, ia, nr, nc, &
    ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `ao`.
    !! Otherwise it does not use `a` and `ao`.
    INTEGER(I4B), INTENT(IN) :: i1
    !! first row of the block
    INTEGER(I4B), INTENT(IN) :: i2
    !! last row of the block
    INTEGER(I4B), INTENT(IN) :: j1
    !! first column of the block
    INTEGER(I4B), INTENT(IN) :: j2
    !! last column of the block
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = number of rows of A + 1
    INTEGER(I4B), INTENT(OUT) :: nr
    !! number of rows of the block
    INTEGER(I4B), INTENT(OUT) :: nc
    !! number of columns of the block
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the block, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(*)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nr + 1
  END SUBROUTINE CSRGetSubmatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                      CSRFilter@UnaryMethods
!----------------------------------------------------------------------------

!> author: David Day
! date: 1989-09-19
! summary: Remove small elements from a CSR matrix
!
! Copies the elements of `A` whose magnitude is larger than a limit. The limit
! depends on `job`. The matrices are in compressed sparse row (CSR) format.
!
! @warning
! `b`, `jb` and `ib` must not be the same arrays as `a`, `ja` and `ia`. The
! result can then be wrong, for example with the compiler option `-O3`.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Set `ierr` to 0 on success
!   - 2026-12-20: Renamed from `filter`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRFilter_test_1.F90)
!
! See also: [[MSRFilter]], [[CSRCleanUp]]

INTERFACE
  MODULE SUBROUTINE CSRFilter(n, job, drptol, a, ja, ia, b, jb, ib, nlen, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 compares with `drptol`.
    !! 2 compares with `drptol` times the 2-norm of the row.
    !! 3 compares with `drptol` times the largest magnitude in the row.
    REAL(DFP), INTENT(IN) :: drptol
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(*)
    !! start of each row in `b` and `jb`, SIZE(ib) = n + 1
    INTEGER(I4B), INTENT(IN) :: nlen
    !! size of `b` and `jb`
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! If `b` and `jb` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRFilter
END INTERFACE

!----------------------------------------------------------------------------
!                                                      MSRFilter@UnaryMethods
!----------------------------------------------------------------------------

!> author: David Day
! date: 1989-09-19
! summary: Remove small elements from an MSR matrix
!
! Copies the elements of `A` whose magnitude is larger than a limit. The limit
! depends on `job`. The matrices are in modified sparse row (MSR) format. The
! diagonal is part of the row when the limit is computed, but the routine
! never removes a diagonal element.
!
! @warning
! `b` and `jb` must not be the same arrays as `a` and `ja`. The result can
! then be wrong, for example with the compiler option `-O3`.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Copy the diagonal, and set `ierr` to 0 on success
!   - 2026-12-20: Renamed from `filterm`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRFilter_test_1.F90)
!
! See also: [[CSRFilter]], [[CSRToMSR]]

INTERFACE
  MODULE SUBROUTINE MSRFilter(n, job, drop, a, ja, b, jb, nlen, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 compares with `drop`.
    !! 2 compares with `drop` times the 2-norm of the row.
    !! 3 compares with `drop` times the largest magnitude in the row.
    REAL(DFP), INTENT(IN) :: drop
    !! drop tolerance
    REAL(DFP), INTENT(IN) :: a(*)
    !! matrix in MSR format.
    !! Elements 1 to `n` are the diagonal.
    !! Elements from `n + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! Elements 1 to `n + 1` are the start of each row in `a` and `ja`.
    !! Elements from `n + 2` on are the column indices.
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! matrix in MSR format.
    !! Elements 1 to `n` are the diagonal.
    !! Elements from `n + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! Elements 1 to `n + 1` are the start of each row in `b` and `jb`.
    !! Elements from `n + 2` on are the column indices.
    INTEGER(I4B), INTENT(IN) :: nlen
    !! size of `b` and `jb`
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! If `b` and `jb` are too small, it is the row where the routine stopped.
  END SUBROUTINE MSRFilter
END INTERFACE

!----------------------------------------------------------------------------
!                                                        CSRSort@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2017-12-20
! summary: Sort the columns of a CSR matrix
!
! Sorts the elements of each row by column index, in increasing order. The
! method is insertion sort. Elements with the same column keep their order.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csort`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRSort_test_1.F90)
!
! See also: [[CSRIsSorted]], [[CSRCleanUp]]

INTERFACE
  MODULE SUBROUTINE CSRSort(n, a, ja, ia, values)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    LOGICAL(LGT), INTENT(IN) :: values
    !! If it is `.TRUE.`, the routine also moves the values in `a`.
    !! Otherwise it does not use `a`.
  END SUBROUTINE CSRSort
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRCleanUp@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Remove duplicate entries and zeros from a CSR matrix
!
! Cleans up a square matrix in compressed sparse row (CSR) format. The result
! replaces the input matrix. The routine adds duplicate entries into one
! element, and can also order the elements of each row.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed empty rows for `job` 2 and 3
!   - 2026-12-20: Renamed from `clncsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRCleanUp_test_1.F90)
!
! See also: [[CSRSort]], [[CSRFilter]], [[SSRToCSR]]

INTERFACE
  MODULE SUBROUTINE CSRCleanUp(job, value2, nrow, a, ja, ia, indu, iwk)
    INTEGER(I4B), INTENT(IN) :: job
    !! 0 does nothing.
    !! 1 adds duplicate entries, and drops zeros if `value2` is not 0.
    !! 2 does the same as 1. It also moves the strict lower part of each row
    !! before the rest of the row.
    !! 3 does the same as 2, and then sorts the columns of each row.
    INTEGER(I4B), INTENT(IN) :: value2
    !! If `value2` is 0, the routine does not use `a`.
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(INOUT) :: indu(nrow)
    !! If `job` is 2 or 3, it is the start of the upper part of each row.
    !! The upper part includes the diagonal.
    !! Otherwise it is a work array.
    INTEGER(I4B), INTENT(INOUT) :: iwk(nrow + 1)
    !! work array, SIZE(iwk) = nrow + 1
  END SUBROUTINE CSRCleanUp
END INTERFACE

!----------------------------------------------------------------------------
!                                                        CSRCopy@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-03
! summary: Copy a CSR matrix
!
! Copies a matrix in compressed sparse row (CSR) format. The copy can start at
! any position of the output arrays.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `copmat`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRCopy_test_1.F90)
!
! See also: [[MSRCopy]], [[CSRGetSubmatrix]]

INTERFACE
  MODULE SUBROUTINE CSRCopy(nrow, a, ja, ia, ao, jao, iao, ipos, job)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the copy, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(OUT) :: iao(*)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: ipos
    !! position of the first element in `ao` and `jao`, usually 1
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also copies the values to `ao`.
    !! Otherwise it does not use `a` and `ao`.
  END SUBROUTINE CSRCopy
END INTERFACE

!----------------------------------------------------------------------------
!                                                        MSRCopy@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Copy an MSR matrix
!
! Copies a matrix in modified sparse row (MSR) format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `msrcop`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRCopy_test_1.F90)
!
! See also: [[CSRCopy]], [[CSRToMSR]]

INTERFACE
  MODULE SUBROUTINE MSRCopy(nrow, a, ja, ao, jao, job)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! matrix in MSR format.
    !! Elements 1 to `nrow` are the diagonal.
    !! Elements from `nrow + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! Elements 1 to `nrow + 1` are the start of each row in `a` and `ja`.
    !! Elements from `nrow + 2` on are the column indices.
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! matrix in MSR format.
    !! Elements 1 to `nrow` are the diagonal.
    !! Elements from `nrow + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(OUT) :: jao(*)
    !! Elements 1 to `nrow + 1` are the start of each row in `ao` and `jao`.
    !! Elements from `nrow + 2` on are the column indices.
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also copies the values to `ao`.
    !! Otherwise it does not use `a` and `ao`.
  END SUBROUTINE MSRCopy
END INTERFACE

!----------------------------------------------------------------------------
!                                                  CSRGetElement@UnaryMethods
!----------------------------------------------------------------------------

!> author: N. M. Nachtigal
! date: 1990-10-28
! summary: Get one element of a CSR matrix
!
! Returns the element `A(i, j)` of a matrix in compressed sparse row (CSR)
! format. For a sorted matrix, the search is faster because it is a binary
! search. The routine does not check `i` and `j`.
!
! Changes:
!
!   - 1991-01-20: Recoded by Y. Saad, who added `iadd` and the search
!     in unsorted rows
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed the search in sorted rows
!   - 2026-12-20: Renamed from `getelm`
!
! Returns:
!   the value of `A(i, j)`, or 0 if the matrix does not store it
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetElement_test_1.F90)
!
! See also: [[CSRGetDiagonal]], [[CSRIsSorted]]

INTERFACE
  MODULE REAL(DFP) FUNCTION CSRGetElement(i, j, a, ja, ia, iadd, sorted)
    INTEGER(I4B), INTENT(IN) :: i
    !! row of the element
    INTEGER(I4B), INTENT(IN) :: j
    !! column of the element
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = number of rows of A + 1
    INTEGER(I4B), INTENT(OUT) :: iadd
    !! position of the element in `a` and `ja`, 0 if not found
    LOGICAL(LGT), INTENT(IN) :: sorted
    !! `.TRUE.` if the columns are in increasing order within each row
  END FUNCTION CSRGetElement
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRGetDiagonal@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Extract a diagonal from a CSR matrix
!
! Copies the diagonal `A(i, i + ioff)` to `diag`. The routine can also remove
! this diagonal from the matrix.
!
! Changes:
!
!   - 1996-02-17: Modified and tested again by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `getdia`
!
! Formula:
!   $$ diag(i) = a_{i,i+ioff} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetDiagonal_test_1.F90)
!
! See also: [[CSRGetDiagonal2]], [[CSRGetDiagonalPositions]], [[CSRToDIA]],
! [[CSRAddDiagonal]]

INTERFACE
  MODULE SUBROUTINE CSRGetDiagonal(nrow, ncol, job, a, ja, ia, nlen, diag, &
    idiag, ioff)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine does not change `a`, `ja` and `ia`.
    !! Otherwise it removes the diagonal from the matrix.
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: nlen
    !! number of elements found
    REAL(DFP), INTENT(INOUT) :: diag(*)
    !! the diagonal, SIZE(diag) = nrow.
    !! Missing elements are zero.
    INTEGER(I4B), INTENT(INOUT) :: idiag(*)
    !! position in `a` of each element of `diag`, before any removal.
    !! It is 0 for a missing element.
    !! SIZE(idiag) = nrow
    INTEGER(I4B), INTENT(IN) :: ioff
    !! offset of the diagonal.
    !! It is 0 for the main diagonal, and negative below it.
  END SUBROUTINE CSRGetDiagonal
END INTERFACE

!----------------------------------------------------------------------------
!                                                CSRGetDiagonal2@UnaryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract a diagonal from a read-only CSR matrix
!
! Copies the diagonal `A(i, i + ioff)` to `diag`. It gives the same result as
! `CSRGetDiagonal` with `job = 0`.
!
! The routine never changes the matrix. Use it when `a`, `ja` or `ia` is
! `INTENT(IN)` in the calling procedure.
!
! Formula:
!   $$ diag(i) = a_{i,i+ioff} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetDiagonal2_test_1.F90)
!
! See also: [[CSRGetDiagonal]], [[CSRGetDiagonalPositions]]

INTERFACE
  MODULE SUBROUTINE CSRGetDiagonal2(nrow, ncol, a, ja, ia, nlen, diag, &
    idiag, ioff)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: nlen
    !! number of elements found
    REAL(DFP), INTENT(INOUT) :: diag(*)
    !! the diagonal, SIZE(diag) = nrow.
    !! Missing elements are zero.
    INTEGER(I4B), INTENT(INOUT) :: idiag(*)
    !! position in `a` of each element of `diag`.
    !! It is 0 for a missing element.
    !! SIZE(idiag) = nrow
    INTEGER(I4B), INTENT(IN) :: ioff
    !! offset of the diagonal.
    !! It is 0 for the main diagonal, and negative below it.
  END SUBROUTINE CSRGetDiagonal2
END INTERFACE

!----------------------------------------------------------------------------
!                                            CSRTransposeInPlace@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Transpose a CSR matrix in place
!
! Replaces a matrix in compressed sparse row (CSR) format by its transpose.
! The columns of the result are not sorted. [[CSRRectToCSC]] returns sorted
! columns, and is better if you do not need an in-place transpose.
!
! If the last columns of `A` are empty, `ncol` becomes smaller.
!
! Changes:
!
!   - 1989-10-11: Modified by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed matrices without nonzeros
!   - 2026-12-20: Renamed from `transp`
!
! Formula:
!   $$ A \leftarrow A^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRTransposeInPlace_test_1.F90)
!
! See also: [[CSRToCSC]], [[CSRRectToCSC]]

INTERFACE
  MODULE SUBROUTINE CSRTransposeInPlace(nrow, ncol, a, ja, ia, iwk, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(INOUT) :: ncol
    !! On entry, it is the number of columns of `A`.
    !! On return, it is the last column of `A` with an element.
    !! This is the number of rows of the transpose.
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! nonzero elements, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(*)
    !! start of each row in `a` and `ja`.
    !! SIZE(ia) = MAX(nrow, ncol) + 1
    INTEGER(I4B), INTENT(INOUT) :: iwk(*)
    !! work array, with the size of `ja`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If a column index exceeds `ncol`, it is the largest column index.
    !! The matrix does not change in this case.
  END SUBROUTINE CSRTransposeInPlace
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSRGetLower@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Extract the lower triangle of a CSR matrix
!
! Copies the lower triangle and the diagonal of a matrix in compressed sparse
! row (CSR) format. The diagonal element becomes the last element of its row.
!
! `ao`, `jao` and `iao` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `getl`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetLower_test_1.F90)
!
! See also: [[CSRGetUpper]], [[CSRToSSR]], [[CSRGetSubmatrix]]

INTERFACE
  MODULE SUBROUTINE CSRGetLower(n, a, ja, ia, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the lower triangle, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(*)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
  END SUBROUTINE CSRGetLower
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSRGetUpper@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Extract the upper triangle of a CSR matrix
!
! Copies the upper triangle and the diagonal of a matrix in compressed sparse
! row (CSR) format. The diagonal element becomes the first element of its row.
!
! `ao`, `jao` and `iao` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `getu`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetUpper_test_1.F90)
!
! See also: [[CSRGetLower]], [[CSRToSSR]], [[CSRGetSubmatrix]]

INTERFACE
  MODULE SUBROUTINE CSRGetUpper(n, a, ja, ia, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the upper triangle, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(*)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
  END SUBROUTINE CSRGetUpper
END INTERFACE

!----------------------------------------------------------------------------
!                                              CSRGetLowerLevels@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the levels of a lower triangular matrix
!
! Groups the equations of a lower triangular system into levels. The equations
! of one level depend only on earlier levels, so they can be solved in
! parallel. The matrix can contain its diagonal or not.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `levels`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetLowerLevels_test_1.F90)
!
! See also: [[MSRLevelLowerSolve]], [[CSRUnitLowerSolve]]

INTERFACE
  MODULE SUBROUTINE CSRGetLowerLevels(n, jal, ial, nlev, lev, ilev, levnum)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    INTEGER(I4B), INTENT(IN) :: jal(*)
    !! column index of each nonzero element
    INTEGER(I4B), INTENT(IN) :: ial(*)
    !! start of each row in `jal`, SIZE(ial) = n + 1
    INTEGER(I4B), INTENT(OUT) :: nlev
    !! number of levels
    INTEGER(I4B), INTENT(INOUT) :: lev(*)
    !! equations in the order of their levels, SIZE(lev) = n
    INTEGER(I4B), INTENT(OUT) :: ilev(*)
    !! start of each level in `lev`, SIZE(ilev) = nlev + 1.
    !! The size `n + 1` is always enough.
    INTEGER(I4B), INTENT(OUT) :: levnum(*)
    !! level of each equation, SIZE(levnum) = n
  END SUBROUTINE CSRGetLowerLevels
END INTERFACE

!----------------------------------------------------------------------------
!                                                   CSRApplyMask@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Extract the elements of a CSR matrix given by a mask
!
! Copies the elements of `A` that are at the positions of a mask. The mask is
! the pattern of another matrix with the same size.
!
! `c`, `jc` and `ic` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amask`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRApplyMask_test_1.F90)
!
! See also: [[CSRGetSubmatrix]], [[CSRFilter]]

INTERFACE
  MODULE SUBROUTINE CSRApplyMask(nrow, ncol, a, ja, ia, jmask, imask, c, jc, &
    ic, iw, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: jmask(*)
    !! column index of each position of the mask
    INTEGER(I4B), INTENT(IN) :: imask(nrow + 1)
    !! start of each row in `jmask`, SIZE(imask) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(nrow + 1)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrow + 1
    LOGICAL(LGT), INTENT(INOUT) :: iw(ncol)
    !! work array, SIZE(iw) = ncol
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRApplyMask
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRPermuteRows@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-05-02
! summary: Permute the rows of a CSR matrix
!
! Moves row `i` of `A` to row `perm(i)`. The routine does not work in place.
!
! Changes:
!
!   - 1991-01-28: Recoded by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `rperm`
!
! Formula:
!   $$ A_o = P A $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRPermuteRows_test_1.F90)
!
! See also: [[CSRPermuteColumns]], [[CSRPermute]], [[CSRGetRows]],
! [[PermuteRealVector]]

INTERFACE
  MODULE SUBROUTINE CSRPermuteRows(nrow, a, ja, ia, ao, jao, iao, perm, job)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(nrow + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: perm(nrow)
    !! new position of each row.
    !! Row `i` of `A` becomes row `perm(i)` of the result.
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `ao`.
    !! Otherwise it does not use `a` and `ao`.
  END SUBROUTINE CSRPermuteRows
END INTERFACE

!----------------------------------------------------------------------------
!                                              CSRPermuteColumns@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-05-02
! summary: Permute the columns of a CSR matrix
!
! Moves column `j` of `A` to column `perm(j)`. The columns of the result are
! not sorted.
!
! `ao`, `jao` and `iao` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 1991-01-28: Modified by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `cperm`
!
! Formula:
!   $$ A_o = A P $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRPermuteColumns_test_1.F90)
!
! See also: [[CSRPermuteRows]], [[CSRPermute]], [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE CSRPermuteColumns(nrow, a, ja, ia, ao, jao, iao, perm, &
    job)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(nrow + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: perm(*)
    !! new position of each column.
    !! Column `j` of `A` becomes column `perm(j)` of the result.
    !! SIZE(perm) = number of columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine computes `ao`, `jao` and `iao`.
    !! Otherwise it computes only `jao`.
  END SUBROUTINE CSRPermuteColumns
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRPermute@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Permute the rows and columns of a CSR matrix
!
! Moves element `A(i, j)` to row `perm(i)` and column `qperm(j)`. For a
! symmetric permutation, the routine uses `perm` for the columns too. The
! columns of the result are not sorted.
!
! The routine does not work in place.
!
! Changes:
!
!   - 1991-01-28: Recoded by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dperm`
!
! Formula:
!   $$ A_o = P A Q $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRPermute_test_1.F90)
!
! See also: [[CSRPermuteRows]], [[CSRPermuteColumns]],
! [[CSRGetRowsPermuteColumns]], [[MSRPermute]]

INTERFACE
  MODULE SUBROUTINE CSRPermute(nrow, a, ja, ia, ao, jao, iao, perm, qperm, &
    job)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(nrow + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: perm(nrow)
    !! new position of each row.
    !! Row `i` of `A` becomes row `perm(i)` of the result.
    INTEGER(I4B), INTENT(IN) :: qperm(*)
    !! new position of each column, used if `job` is 3 or 4.
    !! SIZE(qperm) = number of columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 uses `perm` for rows and columns.
    !! 2 does the same without the values.
    !! 3 uses `perm` for rows and `qperm` for columns.
    !! 4 does the same without the values.
  END SUBROUTINE CSRPermute
END INTERFACE

!----------------------------------------------------------------------------
!                                                   CSRGetRowsAt@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Extract rows of a CSR matrix to a given position
!
! Copies the rows `perm(i1)` to `perm(i2)` of `A`, in this order. The column
! indices do not change. The routine does not work in place.
!
! [[CSRGetRows]] does the same with `ipos = 1`.
!
! Changes:
!
!   - 1991-01-28: Recoded by Y. Saad
!   - 1997-09: Modified for PSPARSLIB
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dperm1`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetRowsAt_test_1.F90)
!
! See also: [[CSRGetRows]], [[CSRGetRowsPermuteColumns]]

INTERFACE
  MODULE SUBROUTINE CSRGetRowsAt(i1, i2, a, ja, ia, b, jb, ib, perm, ipos, &
    job)
    INTEGER(I4B), INTENT(IN) :: i1
    !! first index in `perm`
    INTEGER(I4B), INTENT(IN) :: i2
    !! last index in `perm`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = number of rows of A + 1
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(*)
    !! start of each row in `b` and `jb`, SIZE(ib) = i2 - i1 + 2
    INTEGER(I4B), INTENT(IN) :: perm(*)
    !! rows of `A` to extract
    INTEGER(I4B), INTENT(IN) :: ipos
    !! position of the first element in `b` and `jb`, usually 1
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `b`.
    !! Otherwise it does not use `a` and `b`.
  END SUBROUTINE CSRGetRowsAt
END INTERFACE

!----------------------------------------------------------------------------
!                                       CSRGetRowsPermuteColumns@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Extract rows of a CSR matrix and permute its columns
!
! Copies the rows `rperm(i1)` to `rperm(i2)` of `A`, in this order, and moves
! column `j` to column `cperm(j)`. The result can start at any row of `ib` and
! at any position of `b` and `jb`. The columns of the result are not sorted.
!
! Here are three examples for a matrix with `n` rows.
!
! ```
! ! symmetric permutation
! CALL CSRGetRowsPermuteColumns(1, n, a, ja, ia, b, jb, ib, &
!   cperm, rperm, 1, 1, 1)
! ! symmetric permutation, stored after the matrix itself
! CALL CSRGetRowsPermuteColumns(1, n, a, ja, ia, a, ja, ia(n + 1), &
!   cperm, rperm, 1, ia(n + 1), 1)
! ! off-diagonal elements of a matrix in MSR format
! CALL CSRGetRowsPermuteColumns(1, n, a, ja, ja, b, jb, jb, &
!   cperm, rperm, 1, n + 2, 1)
! ```
!
! @note
! `rperm` holds the old row of each new row. This is the inverse of the
! permutation that [[CSRPermuteRows]] and [[CSRPermute]] use. `cperm` holds
! the new column of each old column. The permutation is symmetric if `rperm`
! is the inverse of `cperm`.
! @endnote
!
! Changes:
!
!   - 1991-01-28: Recoded by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dperm2`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetRowsPermuteColumns_test_1.F90)
!
! See also: [[CSRPermute]], [[CSRGetRowsAt]], [[CSRGetRows]]

INTERFACE
  MODULE SUBROUTINE CSRGetRowsPermuteColumns(i1, i2, a, ja, ia, b, jb, ib, &
    cperm, rperm, istart, ipos, job)
    INTEGER(I4B), INTENT(IN) :: i1
    !! first index in `rperm`
    INTEGER(I4B), INTENT(IN) :: i2
    !! last index in `rperm`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = number of rows of A + 1
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(*)
    !! start of each row in `b` and `jb`.
    !! The routine sets elements `istart` to `istart + i2 - i1 + 1`.
    INTEGER(I4B), INTENT(IN) :: cperm(*)
    !! new position of each column.
    !! Column `j` of `A` becomes column `cperm(j)` of the result.
    INTEGER(I4B), INTENT(IN) :: rperm(*)
    !! rows of `A` to extract
    INTEGER(I4B), INTENT(IN) :: istart
    !! first row of the result in `ib`, usually 1
    INTEGER(I4B), INTENT(IN) :: ipos
    !! position of the first element in `b` and `jb`, usually 1
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `b`.
    !! Otherwise it does not use `a` and `b`.
  END SUBROUTINE CSRGetRowsPermuteColumns
END INTERFACE

!----------------------------------------------------------------------------
!                                                     MSRPermute@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-15
! summary: Permute the rows and columns of an MSR matrix
!
! Moves element `A(i, j)` to row `perm(i)` and column `perm(j)`. The matrix is
! in modified sparse row (MSR) format. The columns of the result are not
! sorted.
!
! The routine does not work in place.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dmperm`
!
! Formula:
!   $$ A_o = P A P^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRPermute_test_1.F90)
!
! See also: [[CSRPermute]]

INTERFACE
  MODULE SUBROUTINE MSRPermute(nrow, a, ja, ao, jao, perm, job)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! matrix in MSR format.
    !! Elements 1 to `nrow` are the diagonal.
    !! Elements from `nrow + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! Elements 1 to `nrow + 1` are the start of each row in `a` and `ja`.
    !! Elements from `nrow + 2` on are the column indices.
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! matrix in MSR format.
    !! Elements 1 to `nrow` are the diagonal.
    !! Elements from `nrow + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! Elements 1 to `nrow + 1` are the start of each row in `ao` and `jao`.
    !! Elements from `nrow + 2` on are the column indices.
    INTEGER(I4B), INTENT(IN) :: perm(nrow)
    !! new position of each row and column
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 permutes the whole matrix.
    !! 2 permutes only the structure and the diagonal.
  END SUBROUTINE MSRPermute
END INTERFACE

!----------------------------------------------------------------------------
!                                              PermuteRealVector@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Permute a real vector in place
!
! Moves element `j` of the vector to position `perm(j)`. The routine changes
! `perm` during the work, and restores it before it returns.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dvperm`
!
! Formula:
!   $$ x(perm(j)) \leftarrow x(j) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PermuteRealVector_test_1.F90)
!
! See also: [[PermuteIntVector]], [[CSRPermuteRows]]

INTERFACE
  MODULE SUBROUTINE PermuteRealVector(n, x, perm)
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the vector, at least 1
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! vector to permute
    INTEGER(I4B), INTENT(INOUT) :: perm(n)
    !! new position of each element
  END SUBROUTINE PermuteRealVector
END INTERFACE

!----------------------------------------------------------------------------
!                                               PermuteIntVector@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Permute an integer vector in place
!
! Moves element `j` of the vector to position `perm(j)`. The routine changes
! `perm` during the work, and restores it before it returns.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `ivperm`
!
! Formula:
!   $$ ix(perm(j)) \leftarrow ix(j) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/PermuteIntVector_test_1.F90)
!
! See also: [[PermuteRealVector]], [[CSRPermuteRows]]

INTERFACE
  MODULE SUBROUTINE PermuteIntVector(n, ix, perm)
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the vector, at least 1
    INTEGER(I4B), INTENT(INOUT) :: ix(n)
    !! vector to permute
    INTEGER(I4B), INTENT(INOUT) :: perm(n)
    !! new position of each element
  END SUBROUTINE PermuteIntVector
END INTERFACE

!----------------------------------------------------------------------------
!                                                CSRGetRowMaxAbs@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Find the largest magnitude in each row
!
! Finds the largest magnitude in each row of a matrix in compressed sparse row
! (CSR) format. The result has the sign of the diagonal element. If the row
! has no diagonal element, the result is positive.
!
! [[CSRGetRowNorms]] finds the same values without the sign.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed the first element of each row
!   - 2026-12-20: Renamed from `retmx`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetRowMaxAbs_test_1.F90)
!
! See also: [[CSRGetRowNorms]], [[CSRDivideRows]]

INTERFACE
  MODULE SUBROUTINE CSRGetRowMaxAbs(n, a, ja, ia, dd)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(OUT) :: dd(*)
    !! largest magnitude of each row, with sign
  END SUBROUTINE CSRGetRowMaxAbs
END INTERFACE

!----------------------------------------------------------------------------
!                                        CSRGetDiagonalPositions@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-03
! summary: Find the positions of the diagonal elements
!
! Finds where the diagonal elements of a matrix in compressed sparse row (CSR)
! format are stored.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `diapos`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetDiagonalPositions_test_1.F90)
!
! See also: [[CSRGetDiagonal]], [[CSRGetUpperStart]]

INTERFACE
  MODULE SUBROUTINE CSRGetDiagonalPositions(n, ja, ia, idiag)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(OUT) :: idiag(n)
    !! position of each diagonal element in `ja`.
    !! It is 0 for a missing element.
  END SUBROUTINE CSRGetDiagonalPositions
END INTERFACE

!----------------------------------------------------------------------------
!                                                  CSRDivideRows@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Scale the rows of a CSR matrix in place
!
! Divides each row of `A` by a number, and stores the inverse of this number
! in `diag`. If the number is 0, the routine does not scale the row and stores
! 1.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: `diag` is now `INTENT(INOUT)`
!   - 2026-12-20: Renamed from `dscaldg`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRDivideRows_test_1.F90)
!
! See also: [[CSRNormalizeRows]], [[CSRScaleRows]], [[CSRGetRowMaxAbs]],
! [[CSRGetRowNorms]]

INTERFACE
  MODULE SUBROUTINE CSRDivideRows(n, a, ja, ia, diag, job)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: diag(*)
    !! On entry, it is the divisor of each row if `job` is 0.
    !! On return, it is the factor of each row.
    !! SIZE(diag) = n
    INTEGER(I4B), INTENT(IN) :: job
    !! 0 divides by the values in `diag`.
    !! 1 divides by the value that [[CSRGetRowMaxAbs]] finds.
    !! 2 divides by the 2-norm of the row.
  END SUBROUTINE CSRDivideRows
END INTERFACE

!----------------------------------------------------------------------------
!                                          CSRSplitBlockDiagonal@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Split the strict lower triangle by diagonal blocks
!
! Divides the rows and columns of `A` into blocks of size `nblk`, and splits
! the strict lower triangle into two parts:
!
! 1. The elements inside the diagonal blocks, in `bdiag`.
! 2. The other elements, in `ao`, `jao` and `iao`.
!
! The routine ignores the diagonal and the upper triangle.
!
! Each block uses `nblk * (nblk - 1) / 2` elements of `bdiag`, stored by rows.
! For `nblk = 3` the order is (2,1), (3,1), (3,2).
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `extbdg`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRSplitBlockDiagonal_test_1.F90)
!
! See also: [[CSRGetLower]], [[CSRToDIA]]

INTERFACE
  MODULE SUBROUTINE CSRSplitBlockDiagonal(n, a, ja, ia, bdiag, nblk, ao, &
    jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(OUT) :: bdiag(*)
    !! elements inside the diagonal blocks.
    !! Missing elements are zero.
    !! The number of blocks is `1 + (n - 1) / nblk`.
    INTEGER(I4B), INTENT(IN) :: nblk
    !! number of rows and columns of each block
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! elements to the left of the diagonal blocks, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(*)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
  END SUBROUTINE CSRSplitBlockDiagonal
END INTERFACE

!----------------------------------------------------------------------------
!                                      CSRGetLowerUpperBandwidth@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Find the lower and upper bandwidth
!
! Finds the bandwidths of a matrix in compressed sparse row (CSR) format. The
! columns can be in any order.
!
! A bandwidth can be negative. For example, `ml = -1` means that all elements
! are above the main diagonal. Both values are `-n` for a matrix without
! elements.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `getbwd`
!
! Formula:
!   $$ m_l = \max_{a_{ij} \ne 0} (i - j) $$
!   $$ m_u = \max_{a_{ij} \ne 0} (j - i) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetLowerUpperBandwidth_test_1.F90)
!
! See also: [[CSRGetBandwidth]], [[CSRToBND]]

INTERFACE
  MODULE SUBROUTINE CSRGetLowerUpperBandwidth(n, ja, ia, ml, mu)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(OUT) :: ml
    !! lower bandwidth
    INTEGER(I4B), INTENT(OUT) :: mu
    !! upper bandwidth
  END SUBROUTINE CSRGetLowerUpperBandwidth
END INTERFACE

!----------------------------------------------------------------------------
!                                                CSRGetBlockSize@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Find the block size of a CSR matrix
!
! Finds the largest `nblk` such that the matrix consists of full square blocks
! of this size. The columns must be in increasing order within each row.
!
! If a block has a missing element, the routine can return a smaller size.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `blkfnd`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetBlockSize_test_1.F90)
!
! See also: [[CSRToBSR]], [[CSRGetBlockRows]]

INTERFACE
  MODULE SUBROUTINE CSRGetBlockSize(nrow, ja, ia, nblk)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: nblk
    !! block size.
    !! It is 1 if there is no larger block.
  END SUBROUTINE CSRGetBlockSize
END INTERFACE

!----------------------------------------------------------------------------
!                                              CSRCheckBlockSize@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Check the block size of a CSR matrix
!
! Checks that the matrix consists of full square blocks of size `nblk`. The
! columns must be in increasing order within each row.
!
! If a block has a missing element, the check fails.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `blkchk`
!
! See also: [[CSRGetBlockSize]]

INTERFACE
  MODULE SUBROUTINE CSRCheckBlockSize(nrow, ja, ia, nblk, imsg)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nblk
    !! block size to check
    INTEGER(I4B), INTENT(OUT) :: imsg
    !! 0 if the block size is correct.
    !! -1 if `nblk` does not divide `nrow`.
    !! -2 if a block starts at a wrong column.
    !! -3 if `nblk` does not divide the length of a row.
    !! -4 if a block is not full, or its rows have different lengths.
  END SUBROUTINE CSRCheckBlockSize
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSRGetDiagonalInfo@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-21
! summary: Count the elements on each diagonal
!
! Counts the elements on each of the `2 * n - 1` diagonals of a square matrix
! in compressed sparse row (CSR) format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `infdia`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetDiagonalInfo_test_1.F90)
!
! See also: [[CSRToDIA]], [[CSRGetDiagonal]]

INTERFACE
  MODULE SUBROUTINE CSRGetDiagonalInfo(n, ja, ia, ind, idiag)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(OUT) :: ind(*)
    !! number of elements on each diagonal, SIZE(ind) = 2 * n - 1.
    !! Element `k` is for the diagonal with offset `k - n`.
    INTEGER(I4B), INTENT(OUT) :: idiag
    !! number of diagonals that have elements
  END SUBROUTINE CSRGetDiagonalInfo
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRMatMulCount@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Count the nonzeros of a matrix product
!
! Counts the nonzeros in each row of `C = A * B`, and in the whole matrix. Use
! it to find the size of the arrays for [[CSRMatMul]].
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amubdg`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRMatMulCount_test_1.F90)
!
! See also: [[CSRMatMul]], [[CSRAddCount]]

INTERFACE
  MODULE SUBROUTINE CSRMatMulCount(nrow, ncol, ncolb, ja, ia, jb, ib, ndegr, &
    nnz, iw)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A` and rows of `B`
    INTEGER(I4B), INTENT(IN) :: ncolb
    !! number of columns of `B`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each nonzero element of `B`
    INTEGER(I4B), INTENT(IN) :: ib(ncol + 1)
    !! start of each row in `jb`, SIZE(ib) = ncol + 1
    INTEGER(I4B), INTENT(OUT) :: ndegr(nrow)
    !! number of nonzeros in each row of `C`
    INTEGER(I4B), INTENT(OUT) :: nnz
    !! number of nonzeros of `C`
    INTEGER(I4B), INTENT(OUT) :: iw(ncolb)
    !! work array
  END SUBROUTINE CSRMatMulCount
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSRAddCount@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Count the nonzeros of a matrix sum
!
! Counts the nonzeros in each row of `C = A + B`, and in the whole matrix. Use
! it to find the size of the arrays for [[CSRAdd]].
!
! A row of `A` must not contain the same column twice.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `aplbdg`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddCount_test_1.F90)
!
! See also: [[CSRAdd]], [[CSRMatMulCount]]

INTERFACE
  MODULE SUBROUTINE CSRAddCount(nrow, ncol, ja, ia, jb, ib, ndegr, nnz, iw)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A` and `B`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A` and `B`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each nonzero element of `B`
    INTEGER(I4B), INTENT(IN) :: ib(nrow + 1)
    !! start of each row in `jb`, SIZE(ib) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ndegr(nrow)
    !! number of nonzeros in each row of `C`
    INTEGER(I4B), INTENT(OUT) :: nnz
    !! number of nonzeros of `C`
    INTEGER(I4B), INTENT(OUT) :: iw(ncol)
    !! work array
  END SUBROUTINE CSRAddCount
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRGetRowNorms@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the norm of each row
!
! Computes the norm of each row of a matrix in compressed sparse row (CSR)
! format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `rnrms`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetRowNorms_test_1.F90)
!
! See also: [[CSRGetColumnNorms]], [[CSRNormalizeRows]], [[CSRGetRowMaxAbs]]

INTERFACE
  MODULE SUBROUTINE CSRGetRowNorms(nrow, nrm, a, ia, diag)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: nrm
    !! 0 selects the max-norm.
    !! 1 selects the 1-norm.
    !! 2 selects the 2-norm.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a`
    REAL(DFP), INTENT(OUT) :: diag(nrow)
    !! norm of each row
  END SUBROUTINE CSRGetRowNorms
END INTERFACE

!----------------------------------------------------------------------------
!                                              CSRGetColumnNorms@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the norm of each column
!
! Computes the norm of each column of a matrix in compressed sparse row (CSR)
! format.
!
! Changes:
!
!   - 2005-10-20: E. Canot reported the limit for rectangular matrices
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed matrices with more columns than rows
!   - 2026-12-20: Renamed from `cnrms`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetColumnNorms_test_1.F90)
!
! See also: [[CSRGetRowNorms]], [[CSRNormalizeColumns]]

INTERFACE
  MODULE SUBROUTINE CSRGetColumnNorms(nrow, nrm, a, ja, ia, diag)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: nrm
    !! 0 selects the max-norm.
    !! 1 selects the 1-norm.
    !! 2 selects the 2-norm.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(OUT) :: diag(*)
    !! norm of each column.
    !! SIZE(diag) = MAX(nrow, number of columns of `A`)
    !! Extra elements are zero if `A` has more rows than columns.
  END SUBROUTINE CSRGetColumnNorms
END INTERFACE

!----------------------------------------------------------------------------
!                                               CSRNormalizeRows@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Scale the rows of a CSR matrix to norm one
!
! Divides each row of `A` by its norm. If a row is zero, the routine stops and
! does not compute `B`.
!
! `b`, `jb` and `ib` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `roscal`
!
! Formula:
!   $$ B = D A $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRNormalizeRows_test_1.F90)
!
! See also: [[CSRNormalizeColumns]], [[CSRGetRowNorms]], [[CSRScaleRows]]

INTERFACE
  MODULE SUBROUTINE CSRNormalizeRows(nrow, job, nrm, a, ja, ia, diag, b, jb, &
    ib, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine computes only `b`.
    !! Otherwise it also computes `jb` and `ib`.
    INTEGER(I4B), INTENT(IN) :: nrm
    !! 0 selects the max-norm.
    !! 1 selects the 1-norm.
    !! 2 selects the 2-norm.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: diag(nrow)
    !! factor of each row, the inverse of its norm
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If a row is zero, it is the number of this row.
  END SUBROUTINE CSRNormalizeRows
END INTERFACE

!----------------------------------------------------------------------------
!                                            CSRNormalizeColumns@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Scale the columns of a CSR matrix to norm one
!
! Divides each column of `A` by its norm. If a column is zero, the routine
! stops and does not compute `B`.
!
! `b`, `jb` and `ib` can be the same arrays as `a`, `ja` and `ia`.
!
! @note
! With more rows than columns, the routine always reports an error. It does
! not know the number of columns, and takes a missing column for a zero
! column.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed matrices with more columns than rows
!   - 2026-12-20: Renamed from `coscal`
!
! Formula:
!   $$ B = A D $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRNormalizeColumns_test_1.F90)
!
! See also: [[CSRNormalizeRows]], [[CSRGetColumnNorms]], [[CSRScaleColumns]]

INTERFACE
  MODULE SUBROUTINE CSRNormalizeColumns(nrow, job, nrm, a, ja, ia, diag, b, &
    jb, ib, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine computes only `b`.
    !! Otherwise it also computes `jb` and `ib`.
    INTEGER(I4B), INTENT(IN) :: nrm
    !! 0 selects the max-norm.
    !! 1 selects the 1-norm.
    !! 2 selects the 2-norm.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: diag(*)
    !! factor of each column, the inverse of its norm.
    !! SIZE(diag) = MAX(nrow, number of columns of `A`)
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If a column is zero, it is the number of this column.
  END SUBROUTINE CSRNormalizeColumns
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSRAddBlock@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add a matrix to a block of another matrix
!
! Adds `B` to the block of `A` that starts at row `ipos` and column `jpos`.
! The result `C` is larger than `A` if the block does not fit in `A`.
!
! The columns of `A` and `B` must be in increasing order within each row. The
! columns of `C` are then sorted too.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed the row after `B`, and the size check
!   - 2026-12-20: Renamed from `addblk`
!
! Formula:
!   $$ C(i, j) = A(i, j) + B(i - ipos + 1, j - jpos + 1) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddBlock_test_1.F90)
!
! See also: [[CSRAddSorted]], [[CSRGetSubmatrix]]

INTERFACE
  MODULE SUBROUTINE CSRAddBlock(nrowa, ncola, a, ja, ia, ipos, jpos, job, &
    nrowb, ncolb, b, jb, ib, nrowc, ncolc, c, jc, ic, nzmx, ierr)
    INTEGER(I4B), INTENT(IN) :: nrowa
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncola
    !! number of columns of `A`
    REAL(DFP), INTENT(IN) :: a(1:*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(1:*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(1:*)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrowa + 1
    INTEGER(I4B), INTENT(IN) :: ipos
    !! row of `A` where the block starts
    INTEGER(I4B), INTENT(IN) :: jpos
    !! column of `A` where the block starts
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine finds only `jc` and `ic`.
    !! Otherwise it also computes the values in `c`.
    INTEGER(I4B), INTENT(IN) :: nrowb
    !! number of rows of `B`
    INTEGER(I4B), INTENT(IN) :: ncolb
    !! number of columns of `B`
    REAL(DFP), INTENT(IN) :: b(1:*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(1:*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(1:*)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrowb + 1
    INTEGER(I4B), INTENT(OUT) :: nrowc
    !! number of rows of `C`
    INTEGER(I4B), INTENT(OUT) :: ncolc
    !! number of columns of `C`
    REAL(DFP), INTENT(INOUT) :: c(1:*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(1:*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(1:*)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrowc + 1
    INTEGER(I4B), INTENT(IN) :: nzmx
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRAddBlock
END INTERFACE

!----------------------------------------------------------------------------
!                                               CSRGetUpperStart@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the start of the upper part of each row
!
! Finds the first element of each row that is on or above the diagonal. The
! columns must be in increasing order within each row. If the row has a
! diagonal element, the result is the position of this element.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed empty rows
!   - 2026-12-20: Renamed from `get1up`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetUpperStart_test_1.F90)
!
! See also: [[CSRGetDiagonalPositions]], [[CSRGetUpper]]

INTERFACE
  MODULE SUBROUTINE CSRGetUpperStart(n, ja, ia, ju)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(OUT) :: ju(*)
    !! position in `ja` of the first upper element of each row.
    !! It is 0 if the row has no upper element.
    !! SIZE(ju) = n
  END SUBROUTINE CSRGetUpperStart
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRGetRows@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1992-02-15
! summary: Extract rows of a CSR matrix
!
! Copies the rows `iperm(i1)` to `iperm(i2)` of `A`, in this order. The column
! indices do not change. The routine does not work in place.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `xtrows`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetRows_test_1.F90)
!
! See also: [[CSRGetRowsAt]], [[CSRPermuteRows]], [[CSRGetSubmatrix]]

INTERFACE
  MODULE SUBROUTINE CSRGetRows(i1, i2, a, ja, ia, ao, jao, iao, iperm, job)
    INTEGER(I4B), INTENT(IN) :: i1
    !! first index in `iperm`
    INTEGER(I4B), INTENT(IN) :: i2
    !! last index in `iperm`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(*)
    !! start of each row in `a` and `ja`, SIZE(ia) = number of rows of A + 1
    REAL(DFP), INTENT(INOUT) :: ao(*)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(*)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(*)
    !! start of each row in `ao` and `jao`, SIZE(iao) = i2 - i1 + 2
    INTEGER(I4B), INTENT(IN) :: iperm(*)
    !! rows of `A` to extract
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `ao`.
    !! Otherwise it does not use `a` and `ao`.
  END SUBROUTINE CSRGetRows
END INTERFACE

!----------------------------------------------------------------------------
!                                                CSRGetBlockRows@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the block rows of a CSR matrix
!
! Groups neighbouring rows that have the same pattern into block rows. The
! columns must be in increasing order within each row.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrkvstr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetBlockRows_test_1.F90)
!
! See also: [[CSRGetBlockColumns]], [[MergeBlockPartitions]], [[CSRToVBR]]

INTERFACE
  MODULE SUBROUTINE CSRGetBlockRows(n, ia, ja, nr, kvstr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(OUT) :: nr
    !! number of block rows
    INTEGER(I4B), INTENT(INOUT) :: kvstr(*)
    !! first row of each block row, SIZE(kvstr) = nr + 1.
    !! The size `n + 1` is always enough.
  END SUBROUTINE CSRGetBlockRows
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSRGetBlockColumns@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Find the block columns of a CSR matrix
!
! Groups neighbouring columns into block columns. Each row then has elements
! in all columns of a block column, or in none. The columns must be in
! increasing order within each row.
!
! The block columns end at the last column that has an element.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Set `iwk(1)` to zero on return
!   - 2026-12-20: Renamed from `csrkvstc`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRGetBlockColumns_test_1.F90)
!
! See also: [[CSRGetBlockRows]], [[MergeBlockPartitions]], [[CSRToVBR]]

INTERFACE
  MODULE SUBROUTINE CSRGetBlockColumns(n, ia, ja, nc, kvstc, iwk)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each nonzero element of `A`
    INTEGER(I4B), INTENT(OUT) :: nc
    !! number of block columns
    INTEGER(I4B), INTENT(INOUT) :: kvstc(*)
    !! first column of each block column, SIZE(kvstc) = nc + 1.
    !! The size `number of columns of A + 1` is always enough.
    INTEGER(I4B), INTENT(INOUT) :: iwk(*)
    !! work array, SIZE(iwk) = number of columns of `A` + 1.
    !! It must be zero on entry.
    !! It is zero on return.
  END SUBROUTINE CSRGetBlockColumns
END INTERFACE

!----------------------------------------------------------------------------
!                                           MergeBlockPartitions@UnaryMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Merge a row partition and a column partition
!
! Merges the first rows of the block rows and the first columns of the block
! columns into one list. The result is one partition for both the rows and the
! columns of a square matrix.
!
! @warning
! The two partitions must end at the same number. Otherwise the routine does
! not set `n` and `kvst`, and reports no error.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `kvstmerge`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MergeBlockPartitions_test_1.F90)
!
! See also: [[CSRGetBlockRows]], [[CSRGetBlockColumns]], [[CSRToVBR]]

INTERFACE
  MODULE SUBROUTINE MergeBlockPartitions(nr, kvstr, nc, kvstc, n, kvst)
    INTEGER(I4B), INTENT(IN) :: nr
    !! number of block rows
    INTEGER(I4B), INTENT(IN) :: kvstr(nr + 1)
    !! first row of each block row
    INTEGER(I4B), INTENT(IN) :: nc
    !! number of block columns
    INTEGER(I4B), INTENT(IN) :: kvstc(nc + 1)
    !! first column of each block column
    INTEGER(I4B), INTENT(INOUT) :: n
    !! number of blocks in the merged partition
    INTEGER(I4B), INTENT(INOUT) :: kvst(*)
    !! first row and column of each block, SIZE(kvst) = n + 1.
    !! The size `nr + nc` is always enough.
  END SUBROUTINE MergeBlockPartitions
END INTERFACE

END MODULE Sparsekit_UnaryMethods

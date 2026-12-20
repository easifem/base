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
! summary: Sums and products of sparse matrices
!
! The code is in the submodule `Sparsekit_AlgebraMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_AlgebraMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRAddScaled
PUBLIC :: CSRMatMul
PUBLIC :: CSRAdd
PUBLIC :: CSRAddSorted
PUBLIC :: CSRAddScaledSorted
PUBLIC :: CSRAddTranspose
PUBLIC :: CSRAddScaledTranspose
PUBLIC :: CSRScaleRows
PUBLIC :: CSRScaleColumns
PUBLIC :: CSRShiftDiagonal
PUBLIC :: CSRAddDiagonal

!----------------------------------------------------------------------------
!                                                 CSRAddScaled@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add a multiple of a sparse matrix to another
!
! Computes `C = A + s * B` for matrices in compressed sparse row (CSR) format.
!
! The columns of `A` and `B` can be in any order within a row. The columns of
! `C` are not sorted. Use [[CSRAddScaledSorted]] to keep sorted rows sorted.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `aplsb`
!
! Formula:
!   $$ C = A + s B $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddScaled_test_1.F90)
!
! See also: [[CSRAdd]], [[CSRAddScaledSorted]], [[CSRAddScaledTranspose]]

INTERFACE
  MODULE SUBROUTINE CSRAddScaled(nrow, ncol, a, ja, ia, s, b, jb, ib, c, jc, &
    ic, nzmax, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`, `B` and `C`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: s
    !! factor of `B`
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(nrow + 1)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: iw(ncol)
    !! work array, SIZE(iw) = ncol
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRAddScaled
END INTERFACE

!----------------------------------------------------------------------------
!                                                    CSRMatMul@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Multiply two sparse matrices
!
! Computes `C = A * B` for matrices in compressed sparse row (CSR) format.
!
! The columns of `A` and `B` can be in any order within a row. The columns of
! `C` are not sorted. [[CSRMatMulCount]] finds the number of nonzeros of `C`.
!
! @note
! The routine does not check the sizes. The number of columns of `A` must
! equal the number of rows of `B`.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amub`
!
! Formula:
!   $$ c_{ij} = \sum_{k} a_{ik} b_{kj} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRMatMul_test_1.F90)
!
! See also: [[CSRMatMulCount]], [[CSRAdd]]

INTERFACE
  MODULE SUBROUTINE CSRMatMul(nrow, ncol, job, a, ja, ia, b, jb, ib, c, jc, &
    ic, nzmax, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `B` and `C`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine finds only `jc` and `ic`.
    !! Otherwise it also computes the values in `c`.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(*)
    !! start of each row in `b` and `jb`, SIZE(ib) = number of rows of `B` + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(*)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: iw(ncol)
    !! work array, SIZE(iw) = ncol
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRMatMul
END INTERFACE

!----------------------------------------------------------------------------
!                                                       CSRAdd@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add two sparse matrices
!
! Computes `C = A + B` for matrices in compressed sparse row (CSR) format.
!
! The columns of `A` and `B` can be in any order within a row. The columns of
! `C` are not sorted. Use [[CSRAddSorted]] to keep sorted rows sorted.
! [[CSRAddCount]] finds the number of nonzeros of `C`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `aplb`
!
! Formula:
!   $$ C = A + B $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAdd_test_1.F90)
!
! See also: [[CSRAddSorted]], [[CSRAddScaled]], [[CSRAddCount]]

INTERFACE
  MODULE SUBROUTINE CSRAdd(nrow, ncol, job, a, ja, ia, b, jb, ib, c, jc, ic, &
    nzmax, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine finds only `jc` and `ic`.
    !! Otherwise it also computes the values in `c`.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(nrow + 1)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: iw(ncol)
    !! work array, SIZE(iw) = ncol
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRAdd
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRAddSorted@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add two sparse matrices with sorted rows
!
! Computes `C = A + B` for matrices in compressed sparse row (CSR) format.
!
! The columns of `A` and `B` must be in increasing order within each row. The
! columns of `C` are then sorted too. Use [[CSRAdd]] for unsorted matrices.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed rows that are empty in both matrices
!   - 2026-12-20: Renamed from `aplb1`
!
! Formula:
!   $$ C = A + B $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddSorted_test_1.F90)
!
! See also: [[CSRAdd]], [[CSRAddScaledSorted]], [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE CSRAddSorted(nrow, ncol, job, a, ja, ia, b, jb, ib, c, &
    jc, ic, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine finds only `jc` and `ic`.
    !! Otherwise it also computes the values in `c`.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(nrow + 1)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRAddSorted
END INTERFACE

!----------------------------------------------------------------------------
!                                           CSRAddScaledSorted@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add a multiple of a sparse matrix to another, with sorted rows
!
! Computes `C = A + s * B` for matrices in compressed sparse row (CSR) format.
!
! The columns of `A` and `B` must be in increasing order within each row. The
! columns of `C` are then sorted too. Use [[CSRAddScaled]] for unsorted
! matrices.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: `nzmax` can equal the number of nonzeros of `C`
!   - 2026-12-20: Renamed from `aplsb1`
!
! Formula:
!   $$ C = A + s B $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddScaledSorted_test_1.F90)
!
! See also: [[CSRAddScaled]], [[CSRAddSorted]], [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE CSRAddScaledSorted(nrow, ncol, a, ja, ia, s, b, jb, ib, &
    c, jc, ic, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`, `B` and `C`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: s
    !! factor of `B`
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(nrow + 1)
    !! start of each row in `c` and `jc`, SIZE(ic) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c` and `jc`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `c` and `jc` are too small, it is the row where the routine stopped.
  END SUBROUTINE CSRAddScaledSorted
END INTERFACE

!----------------------------------------------------------------------------
!                                              CSRAddTranspose@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add or subtract the transpose of a sparse matrix
!
! Computes `C = A + TRANSPOSE(B)` or `C = A - TRANSPOSE(B)` for matrices in
! compressed sparse row (CSR) format.
!
! The routine uses the coordinate format internally. For this reason `ic` must
! be as long as `c` and `jc`. The columns of `C` are not sorted.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed results for matrices with more rows than columns,
!     and for a `B` with few nonzeros
!   - 2026-12-20: Renamed from `apmbt`
!
! Formula:
!   $$ C = A \pm B^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddTranspose_test_1.F90)
!
! See also: [[CSRAddScaledTranspose]], [[CSRAdd]], [[CSRRectToCSC]]

INTERFACE
  MODULE SUBROUTINE CSRAddTranspose(nrow, ncol, job, a, ja, ia, b, jb, ib, &
    c, jc, ic, nzmax, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A` and `C`, and columns of `B`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A` and `C`, and rows of `B`
    INTEGER(I4B), INTENT(IN) :: job
    !! -1 computes `A - TRANSPOSE(B)`.
    !! 0 finds only the structure of `C`.
    !! Any other value computes `A + TRANSPOSE(B)`.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(ncol + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = ncol + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(*)
    !! start of each row in `c` and `jc`.
    !! SIZE(ic) must be at least `nzmax` and `nrow + 1`.
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c`, `jc` and `ic`
    INTEGER(I4B), INTENT(OUT) :: iw(*)
    !! work array, SIZE(iw) = MAX(ncol, nrow + 1)
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! It is -1 if `nzmax` is less than the nonzeros of `A` or of `B`.
    !! If `C` does not fit, it is the row where the routine stopped.
  END SUBROUTINE CSRAddTranspose
END INTERFACE

!----------------------------------------------------------------------------
!                                        CSRAddScaledTranspose@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Add a multiple of the transpose of a sparse matrix
!
! Computes `C = A + s * TRANSPOSE(B)` for matrices in compressed sparse row
! (CSR) format.
!
! The routine uses the coordinate format internally. For this reason `ic` must
! be as long as `c` and `jc`. The columns of `C` are not sorted.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed results for matrices with more rows than columns,
!     and for a `B` with few nonzeros
!   - 2026-12-20: Renamed from `aplsbt`
!
! Formula:
!   $$ C = A + s B^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddScaledTranspose_test_1.F90)
!
! See also: [[CSRAddTranspose]], [[CSRAddScaled]], [[CSRRectToCSC]]

INTERFACE
  MODULE SUBROUTINE CSRAddScaledTranspose(nrow, ncol, a, ja, ia, s, b, jb, &
    ib, c, jc, ic, nzmax, iw, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A` and `C`, and columns of `B`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A` and `C`, and rows of `B`
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: s
    !! factor of `TRANSPOSE(B)`
    REAL(DFP), INTENT(IN) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(IN) :: ib(ncol + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = ncol + 1
    REAL(DFP), INTENT(INOUT) :: c(*)
    !! nonzero elements of `C`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jc(*)
    !! column index of each element in `c`
    INTEGER(I4B), INTENT(INOUT) :: ic(*)
    !! start of each row in `c` and `jc`.
    !! SIZE(ic) must be at least `nzmax` and `nrow + 1`.
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `c`, `jc` and `ic`
    INTEGER(I4B), INTENT(OUT) :: iw(*)
    !! work array, SIZE(iw) = MAX(ncol, nrow + 1)
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! It is -1 if `nzmax` is less than the nonzeros of `A` or of `B`.
    !! If `C` does not fit, it is the row where the routine stopped.
  END SUBROUTINE CSRAddScaledTranspose
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRScaleRows@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Scale the rows of a sparse matrix
!
! Multiplies a sparse matrix from the left by a diagonal matrix. This scales
! row `i` of `A` by `diag(i)`. The matrices are in compressed sparse row (CSR)
! format.
!
! `b` can be the same array as `a`. In this case use `job = 0`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `diamua`
!
! Formula:
!   $$ b_{ij} = d_i a_{ij} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRScaleRows_test_1.F90)
!
! See also: [[CSRScaleColumns]], [[CSRNormalizeRows]]

INTERFACE
  MODULE SUBROUTINE CSRScaleRows(nrow, job, a, ja, ia, diag, b, jb, ib)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine computes only `b`.
    !! Otherwise it also copies `ja` to `jb` and `ia` to `ib`.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: diag(nrow)
    !! factor of each row, SIZE(diag) = nrow
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
  END SUBROUTINE CSRScaleRows
END INTERFACE

!----------------------------------------------------------------------------
!                                              CSRScaleColumns@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Scale the columns of a sparse matrix
!
! Multiplies a sparse matrix from the right by a diagonal matrix. This scales
! column `j` of `A` by `diag(j)`. The matrices are in compressed sparse row
! (CSR) format.
!
! `b` can be the same array as `a`. In this case use `job = 0`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: `diag` has one value per column, not per row
!   - 2026-12-20: Renamed from `amudia`
!
! Formula:
!   $$ b_{ij} = a_{ij} d_j $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRScaleColumns_test_1.F90)
!
! See also: [[CSRScaleRows]], [[CSRNormalizeColumns]]

INTERFACE
  MODULE SUBROUTINE CSRScaleColumns(nrow, job, a, ja, ia, diag, b, jb, ib)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine computes only `b`.
    !! Otherwise it also copies `ja` to `jb` and `ia` to `ib`.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: diag(*)
    !! factor of each column, SIZE(diag) = number of columns of `A`
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
  END SUBROUTINE CSRScaleColumns
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSRShiftDiagonal@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-07-19
! summary: Add a scalar to the diagonal of a sparse matrix
!
! Computes `A = A + scal * I` in place. `A` is in compressed sparse row (CSR)
! format.
!
! If a diagonal element is missing from the structure of `A`, the routine
! inserts it. The arrays `a` and `ja` need room for up to `nrow` more
! elements. The routine does not check this.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed `iw` after an insertion
!   - 2026-12-20: Renamed from `aplsca`
!
! Formula:
!   $$ A \leftarrow A + s I $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRShiftDiagonal_test_1.F90)
!
! See also: [[CSRAddDiagonal]], [[CSRGetDiagonalPositions]]

INTERFACE
  MODULE SUBROUTINE CSRShiftDiagonal(nrow, a, ja, ia, scal, iw)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(INOUT) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: scal
    !! value added to the diagonal
    INTEGER(I4B), INTENT(INOUT) :: iw(*)
    !! positions of the diagonal elements in `a`, SIZE(iw) = nrow
  END SUBROUTINE CSRShiftDiagonal
END INTERFACE

!----------------------------------------------------------------------------
!                                               CSRAddDiagonal@AlgebraMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1990-07-19
! summary: Add a diagonal matrix to a sparse matrix
!
! Computes `B = A + Diag` for a matrix `A` in compressed sparse row (CSR)
! format.
!
! `b`, `jb` and `ib` can be the same arrays as `a`, `ja` and `ia`. In this
! case use `job = 0`.
!
! If a diagonal element is missing from the structure of `A`, the routine
! inserts it. The arrays `b` and `jb` need room for up to `nrow` more
! elements. The routine does not check this.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed `iw` after an insertion, and the diagonal of `B` when
!     `A` lacks a diagonal element
!   - 2026-12-20: Renamed from `apldia`
!
! Formula:
!   $$ b_{ij} = a_{ij} + \delta_{ij} d_i $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRAddDiagonal_test_1.F90)
!
! See also: [[CSRShiftDiagonal]], [[CSRGetDiagonalPositions]]

INTERFACE
  MODULE SUBROUTINE CSRAddDiagonal(nrow, job, a, ja, ia, diag, b, jb, ib, iw)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! 0 for a call in place; `b`, `jb` and `ib` already hold `A`.
    !! Otherwise the routine first copies `A` to them.
    REAL(DFP), INTENT(IN) :: a(*)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(*)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: diag(nrow)
    !! values added to the diagonal, SIZE(diag) = nrow
    REAL(DFP), INTENT(INOUT) :: b(*)
    !! nonzero elements of `B`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jb(*)
    !! column index of each element in `b`
    INTEGER(I4B), INTENT(INOUT) :: ib(nrow + 1)
    !! start of each row in `b` and `jb`, SIZE(ib) = nrow + 1
    INTEGER(I4B), INTENT(INOUT) :: iw(*)
    !! positions of the diagonal elements in `b`, SIZE(iw) = nrow
  END SUBROUTINE CSRAddDiagonal
END INTERFACE

END MODULE Sparsekit_AlgebraMethods

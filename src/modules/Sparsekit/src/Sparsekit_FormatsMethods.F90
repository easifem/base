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
! summary: Convert sparse matrices between storage formats
!
! The code is in the submodule `Sparsekit_FormatsMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_FormatsMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRToDense
PUBLIC :: DenseToCSR
PUBLIC :: COOToCSR
PUBLIC :: COOToCSRInPlace
PUBLIC :: CSRToCOO
PUBLIC :: CSRToSSR
PUBLIC :: SSRToCSR
PUBLIC :: SSRToCSRBasic
PUBLIC :: CSRToELL
PUBLIC :: ELLToCSR
PUBLIC :: CSRToMSR
PUBLIC :: MSRToCSR
PUBLIC :: CSRToCSC
PUBLIC :: CSRRectToCSC
PUBLIC :: CSRToLNK
PUBLIC :: LNKToCSR
PUBLIC :: CSRToDIA
PUBLIC :: DIAToCSR
PUBLIC :: BSRToCSR
PUBLIC :: CSRToBSR
PUBLIC :: CSRToBND
PUBLIC :: BNDToCSR
PUBLIC :: CSRToSSK
PUBLIC :: SSKToSSR
PUBLIC :: CSRToJAD
PUBLIC :: JADToCSR
PUBLIC :: COOToELL
PUBLIC :: COOToELLChecked
PUBLIC :: CSRToUSS
PUBLIC :: USSToCSR
PUBLIC :: CSRToSSS
PUBLIC :: SSSToCSR
PUBLIC :: CSRToVBR
PUBLIC :: VBRToCSR
PUBLIC :: CSRIsSorted

! private helpers
PRIVATE :: CountingSortDescending

!----------------------------------------------------------------------------
!                                                   CSRToDense@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to a dense matrix
!
! Converts a matrix in compressed sparse row (CSR) format to a dense array. If
! an entry occurs more than once, the last value is stored.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrdns`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToDense_test_1.F90)
!
! See also: [[DenseToCSR]]

INTERFACE
  MODULE SUBROUTINE CSRToDense(nrow, ncol, a, ja, ia, dns, ndns, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: ndns
    !! first dimension of `dns`, at least `nrow`.
    !! Not used, because `dns` has assumed shape.
    REAL(DFP), INTENT(OUT) :: dns(:, :)
    !! dense matrix `A`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If a column index exceeds `ncol`, it is the row where the routine
    !! stopped.
  END SUBROUTINE CSRToDense
END INTERFACE

!----------------------------------------------------------------------------
!                                                   DenseToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a dense matrix to a CSR matrix
!
! Converts a dense array to compressed sparse row (CSR) format. The routine
! drops an element only if it is exactly zero. The columns are in increasing
! order within each row.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dnscsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/DenseToCSR_test_1.F90)
!
! See also: [[CSRToDense]], [[CSRFilter]]

INTERFACE
  MODULE SUBROUTINE DenseToCSR(nrow, ncol, nzmax, dns, ndns, a, ja, ia, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `a` and `ja`
    INTEGER(I4B), INTENT(IN) :: ndns
    !! first dimension of `dns`, at least `nrow`.
    !! Not used, because `dns` has assumed shape.
    REAL(DFP), INTENT(IN) :: dns(:, :)
    !! dense matrix `A`
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `a` and `ja` are too small, it is the row where the routine stopped.
  END SUBROUTINE DenseToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     COOToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a coordinate matrix to a CSR matrix
!
! Converts a matrix in coordinate (COO) format to compressed sparse row (CSR)
! format. The entries can be in any order. Within a row, the result keeps the
! order of the input, so its columns are not sorted.
!
! Use [[COOToCSRInPlace]] to convert the matrix in place.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `coocsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/COOToCSR_test_1.F90)
!
! See also: [[COOToCSRInPlace]], [[CSRToCOO]], [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE COOToCSR(nrow, nnz, a, ir, jc, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: nnz
    !! number of nonzero elements of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`
    INTEGER(I4B), INTENT(IN) :: ir(:)
    !! row index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: jc(:)
    !! column index of each element in `a`
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
  END SUBROUTINE COOToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                              COOToCSRInPlace@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09-26
! summary: Convert a coordinate matrix to a CSR matrix in place
!
! Converts a matrix in coordinate (COO) format to compressed sparse row (CSR)
! format. The result replaces the input arrays. The columns of the result are
! not sorted.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed matrices without nonzeros
!   - 2026-12-20: Renamed from `coicsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/COOToCSRInPlace_test_1.F90)
!
! See also: [[COOToCSR]], [[CSRToCOO]], [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE COOToCSRInPlace(n, nnz, job, a, ja, ia, iwk)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: nnz
    !! number of nonzero elements of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also moves the values in `a`.
    !! Otherwise it does not use `a`.
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`.
    !! On return they are stored by rows.
    INTEGER(I4B), INTENT(INOUT) :: ja(nnz)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(:)
    !! On entry, it is the row index of each element in `a`.
    !! On return, it is the start of each row in `a` and `ja`.
    !! SIZE(ia) = MAX(nnz, n + 1)
    INTEGER(I4B), INTENT(INOUT) :: iwk(n + 1)
    !! work array, SIZE(iwk) = n + 1
  END SUBROUTINE COOToCSRInPlace
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToCOO@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to a coordinate matrix
!
! Converts a matrix in compressed sparse row (CSR) format to coordinate (COO)
! format. The order of the elements does not change.
!
! `ao` can be the same array as `a`, and `jc` can be the same array as `ja`.
! In that case `job = 1` is enough, because only `ir` is new.
!
! @warning
! `ir` must not be the same array as `ia`.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrcoo`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToCOO_test_1.F90)
!
! See also: [[COOToCSR]], [[COOToCSRInPlace]]

INTERFACE
  MODULE SUBROUTINE CSRToCOO(nrow, job, nzmax, a, ja, ia, nnz, ao, ir, jc, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! 1 computes only `ir`.
    !! 2 computes `ir` and `jc`.
    !! 3 computes `ir`, `jc` and `ao`.
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `ao`, `ir` and `jc`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(INOUT) :: nnz
    !! number of nonzero elements of `A`
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`
    INTEGER(I4B), INTENT(INOUT) :: ir(:)
    !! row index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: jc(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, 1 if `nzmax` is less than `nnz`
  END SUBROUTINE CSRToCOO
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToSSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Extract the lower triangle of a CSR matrix
!
! Copies the lower triangle and the diagonal of `A`. For a symmetric matrix,
! this converts compressed sparse row (CSR) format to symmetric sparse row
! (SSR) format. The diagonal element becomes the last element of its row.
!
! `ao`, `jao` and `iao` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrssr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToSSR_test_1.F90)
!
! See also: [[SSRToCSR]], [[SSRToCSRBasic]], [[CSRGetLower]]

INTERFACE
  MODULE SUBROUTINE CSRToSSR(nrow, a, ja, ia, nzmax, ao, jao, iao, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `ao` and `jao`
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of the lower triangle, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `ao` and `jao` are too small, it is the row where the routine
    !! stopped.
  END SUBROUTINE CSRToSSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SSRToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Expand a symmetric sparse matrix to full CSR format
!
! Adds the transpose of `A` to `A`, without counting the diagonal twice. This
! converts symmetric sparse row (SSR) format to compressed sparse row (CSR)
! format.
!
! The input can also be any square CSR matrix. The result is then the
! symmetrized matrix, and `job` selects how to treat duplicate entries.
!
! @warning
! `ao`, `jao` and `iao` must not be the same arrays as `a`, `ja` and `ia`. The
! result can then be wrong, for example with the compiler option `-O3`.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed empty rows for `job` 2 and 3
!   - 2026-12-20: Renamed from `ssrcsr`
!
! Formula:
!   $$ A_o = A + A^T - \mathrm{diag}(A) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/SSRToCSR_test_1.F90)
!
! See also: [[SSRToCSRBasic]], [[CSRToSSR]]

INTERFACE
  MODULE SUBROUTINE SSRToCSR(job, value2, nrow, a, ja, ia, nzmax, ao, jao, &
    iao, indu, iwk, ierr)
    INTEGER(I4B), INTENT(IN) :: job
    !! 0 keeps duplicate entries.
    !! 1 adds duplicate entries, and drops zeros if `value2` is not 0.
    !! 2 does the same as 1. It also moves the strict lower part of each row
    !! before the rest of the row.
    !! 3 does the same as 2, and then sorts the columns of each row.
    INTEGER(I4B), INTENT(IN) :: value2
    !! If `value2` is 0, the routine does not use `a` and `ao`.
    !! Otherwise it also computes the values in `ao`.
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `ao` and `jao`
    REAL(DFP), INTENT(INOUT) :: ao(nzmax)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(nzmax)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(nrow + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(INOUT) :: indu(nrow)
    !! If `job` is 2 or 3, it is the start of the upper part of each row.
    !! The upper part includes the diagonal.
    !! Otherwise it is a work array.
    INTEGER(I4B), INTENT(INOUT) :: iwk(nrow + 1)
    !! work array, SIZE(iwk) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `ao` and `jao` are too small, it is the value needed for `nzmax`.
  END SUBROUTINE SSRToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                SSRToCSRBasic@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Expand a lower triangular matrix to full CSR format
!
! Adds the transpose of `A` to `A`, without counting the diagonal twice. `A`
! is the lower triangle of a symmetric matrix. Each row of the result has the
! elements of the lower triangle first, and then those of the upper triangle.
!
! [[SSRToCSR]] does the same and accepts any square matrix.
!
! @warning
! `ao`, `jao` and `iao` must not be the same arrays as `a`, `ja` and `ia`. The
! result can then be wrong, for example with the compiler option `-O3`.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed rows without a diagonal element, and rows
!     where it is not the last element
!   - 2026-12-20: Renamed from `xssrcsr`
!
! Formula:
!   $$ A_o = A + A^T - \mathrm{diag}(A) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/SSRToCSRBasic_test_1.F90)
!
! See also: [[SSRToCSR]], [[CSRToSSR]]

INTERFACE
  MODULE SUBROUTINE SSRToCSRBasic(nrow, a, ja, ia, nzmax, ao, jao, iao, &
    indu, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `ao` and `jao`
    REAL(DFP), INTENT(INOUT) :: ao(nzmax)
    !! nonzero elements of the result, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(nzmax)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(nrow + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
    INTEGER(I4B), INTENT(INOUT) :: indu(nrow + 1)
    !! work array, SIZE(indu) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `ao` and `jao` are too small, it is the value needed for `nzmax`.
  END SUBROUTINE SSRToCSRBasic
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToELL@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to ELLPACK format
!
! Converts a matrix in compressed sparse row (CSR) format to ELLPACK-ITPACK
! format. Both arrays have one row for each row of `A`.
!
! Short rows are filled with zeros in `coef`, and with the row number in
! `jcoef`.
!
! @note
! If `A` has more rows than columns, the column index of a filled element can
! exceed the number of columns. [[ELLMatVec]] then reads outside `x`.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrell`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToELL_test_1.F90)
!
! See also: [[ELLToCSR]], [[COOToELL]], [[COOToELLChecked]], [[ELLMatVec]]

INTERFACE
  MODULE SUBROUTINE CSRToELL(nrow, a, ja, ia, maxcol, coef, jcoef, ncoef, &
    ndiag, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: maxcol
    !! number of columns of `coef` and `jcoef`
    INTEGER(I4B), INTENT(IN) :: ncoef
    !! first dimension of `coef` and `jcoef`, at least `nrow`.
    !! Not used, because `coef` and `jcoef` have assumed shape.
    REAL(DFP), INTENT(INOUT) :: coef(:, :)
    !! nonzero elements of `A`.
    !! Row `i` is stored in `coef(i, 1:ndiag)`.
    INTEGER(I4B), INTENT(INOUT) :: jcoef(:, :)
    !! column index of each element in `coef`
    INTEGER(I4B), INTENT(INOUT) :: ndiag
    !! number of elements in the longest row of `A`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, 1 if `ndiag` exceeds `maxcol`
  END SUBROUTINE CSRToELL
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ELLToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert an ELLPACK matrix to a CSR matrix
!
! Converts a matrix in ELLPACK-ITPACK format to compressed sparse row (CSR)
! format. The routine drops an element only if it is exactly zero.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `ellcsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ELLToCSR_test_1.F90)
!
! See also: [[CSRToELL]]

INTERFACE
  MODULE SUBROUTINE ELLToCSR(nrow, coef, jcoef, ncoef, ndiag, a, ja, ia, &
    nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ncoef
    !! first dimension of `coef` and `jcoef`, at least `nrow`.
    !! Not used, because `coef` and `jcoef` have assumed shape.
    REAL(DFP), INTENT(IN) :: coef(:, :)
    !! nonzero elements of `A`.
    !! Row `i` is stored in `coef(i, 1:ndiag)`.
    INTEGER(I4B), INTENT(IN) :: jcoef(:, :)
    !! column index of each element in `coef`
    INTEGER(I4B), INTENT(IN) :: ndiag
    !! number of columns used in `coef` and `jcoef`
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `a` and `ja`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `a` and `ja` are too small, it is `nzmax + 1`.
  END SUBROUTINE ELLToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToMSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-09
! summary: Convert a CSR matrix to a modified sparse row matrix
!
! Converts a matrix in compressed sparse row (CSR) format to modified sparse
! row (MSR) format. The MSR format stores the diagonal apart from the other
! elements. It is also known as the Bell Labs format. A missing diagonal
! element is stored as zero.
!
! The routine needs two work arrays, and there are two ways to save memory:
!
! 1. To convert in place, pass `a` and `ja` also as `ao` and `jao`. In this
!    case `wk` and `iwk` must be separate arrays.
! 2. Otherwise, pass `ao` and `jao` also as `wk` and `iwk`.
!
! Changes:
!
!   - 1990-02-27: Checked again by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrmsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToMSR_test_1.F90)
!
! See also: [[MSRToCSR]], [[MSRMatVec]]

INTERFACE
  MODULE SUBROUTINE CSRToMSR(n, a, ja, ia, ao, jao, wk, iwk)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! matrix in MSR format.
    !! Elements 1 to `n` are the diagonal.
    !! Elements from `n + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! Elements 1 to `n + 1` are the start of each row in `ao` and `jao`.
    !! Elements from `n + 2` on are the column indices.
    REAL(DFP), INTENT(INOUT) :: wk(n)
    !! work array, SIZE(wk) = n
    INTEGER(I4B), INTENT(INOUT) :: iwk(n + 1)
    !! work array, SIZE(iwk) = n + 1
  END SUBROUTINE CSRToMSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     MSRToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a modified sparse row matrix to a CSR matrix
!
! Converts a matrix in modified sparse row (MSR) format to compressed sparse
! row (CSR) format. The result contains all diagonal elements, including
! zeros.
!
! If the columns of `A` are sorted within each row, the result is sorted too.
! `ao` and `jao` can be the same arrays as `a` and `ja`.
!
! Changes:
!
!   - 1994-05-29: R. Bramley (Indiana) changed it to work in place
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `msrcsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRToCSR_test_1.F90)
!
! See also: [[CSRToMSR]]

INTERFACE
  MODULE SUBROUTINE MSRToCSR(n, a, ja, ao, jao, iao, wk, iwk)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! matrix in MSR format.
    !! Elements 1 to `n` are the diagonal.
    !! Elements from `n + 2` on are the other nonzeros, stored by rows.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! Elements 1 to `n + 1` are the start of each row in `a` and `ja`.
    !! Elements from `n + 2` on are the column indices.
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(n + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
    REAL(DFP), INTENT(INOUT) :: wk(n)
    !! work array, SIZE(wk) = n
    INTEGER(I4B), INTENT(INOUT) :: iwk(n + 1)
    !! work array, SIZE(iwk) = n + 1
  END SUBROUTINE MSRToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToCSC@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Transpose a square CSR matrix
!
! Computes the transpose of a square matrix in compressed sparse row (CSR)
! format. The result is also the matrix `A` in compressed sparse column (CSC)
! format. Use [[CSRRectToCSC]] for a rectangular matrix.
!
! The columns of the result are in increasing order within each row.
!
! With `ipos` you can append the result to the arrays of `A`. To do this, use
! `ipos = ia(n + 1)`, pass `a` and `ja` also as `ao` and `jao`, and pass
! `ia(n + 2)` as `iao`. With `ipos = 1` the routine does not work in place.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrcsc`
!
! Formula:
!   $$ A_o = A^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToCSC_test_1.F90)
!
! See also: [[CSRRectToCSC]], [[CSRTransposeInPlace]]

INTERFACE
  MODULE SUBROUTINE CSRToCSC(n, job, ipos, a, ja, ia, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `ao`.
    !! Otherwise it does not use `a` and `ao`.
    INTEGER(I4B), INTENT(IN) :: ipos
    !! position of the first element in `ao` and `jao`, usually 1
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of the transpose, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(n + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
  END SUBROUTINE CSRToCSC
END INTERFACE

!----------------------------------------------------------------------------
!                                                 CSRRectToCSC@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Transpose a rectangular CSR matrix
!
! Computes the transpose of a matrix in compressed sparse row (CSR) format.
! The result is also the matrix `A` in compressed sparse column (CSC) format.
!
! The columns of the result are in increasing order within each row.
!
! With `ipos` you can append the result to the arrays of `A`. To do this, use
! `ipos = ia(n + 1)`, pass `a` and `ja` also as `ao` and `jao`, and pass
! `ia(n + 2)` as `iao`. With `ipos = 1` the routine does not work in place.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrcsc2`
!
! Formula:
!   $$ A_o = A^T $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRRectToCSC_test_1.F90)
!
! See also: [[CSRToCSC]], [[CSRTransposeInPlace]]

INTERFACE
  MODULE SUBROUTINE CSRRectToCSC(n, n2, job, ipos, a, ja, ia, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: n2
    !! number of columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine also computes the values in `ao`.
    !! Otherwise it does not use `a` and `ao`.
    INTEGER(I4B), INTENT(IN) :: ipos
    !! position of the first element in `ao` and `jao`, usually 1
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of the transpose, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(n2 + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n2 + 1
  END SUBROUTINE CSRRectToCSC
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToLNK@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-02-21
! summary: Convert a CSR matrix to linked list format
!
! Computes the links that convert compressed sparse row (CSR) format to linked
! list format. The arrays `a` and `ja` of the matrix stay the same.
!
! To read row `i`, start at position `k = ia(i)`. The next element is at
! position `link(k)`. The row ends when the position is 0.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed rows with one element
!   - 2026-12-20: Renamed from `csrlnk`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToLNK_test_1.F90)
!
! See also: [[LNKToCSR]]

INTERFACE
  MODULE SUBROUTINE CSRToLNK(n, ia, link)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(INOUT) :: ia(n + 1)
    !! On entry, it is the start of each row in `a` and `ja`.
    !! On return, it is the position of the first element of each row.
    !! It is 0 for an empty row.
    !! SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(INOUT) :: link(:)
    !! position of the next element of the same row.
    !! It is 0 for the last element.
    !! SIZE(link) = number of nonzero elements of `A`
  END SUBROUTINE CSRToLNK
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LNKToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-02-21
! summary: Convert a linked list matrix to a CSR matrix
!
! Converts a matrix in linked list format to compressed sparse row (CSR)
! format. [[CSRToLNK]] describes the linked list format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `lnkcsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/LNKToCSR_test_1.F90)
!
! See also: [[CSRToLNK]]

INTERFACE
  MODULE SUBROUTINE LNKToCSR(n, a, jcol, istart, link, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`
    INTEGER(I4B), INTENT(IN) :: jcol(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: istart(n)
    !! position of the first element of each row, 0 for an empty row
    INTEGER(I4B), INTENT(IN) :: link(:)
    !! position of the next element of the same row.
    !! It is 0 for the last element.
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
  END SUBROUTINE LNKToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToDIA@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Extract diagonals from a CSR matrix
!
! Copies `idiag` diagonals of `A` to `diag`. This converts compressed sparse
! row (CSR) format to diagonal format. The other elements can be stored in a
! new CSR matrix.
!
! The caller can select the diagonals with `ioff`. The routine can also select
! the diagonals that have the most elements. If two diagonals have the same
! number of elements, it takes the left one first.
!
! `ao`, `jao` and `iao` can be the same arrays as `a`, `ja` and `ia`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrdia`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToDIA_test_1.F90)
!
! See also: [[DIAToCSR]], [[CSRGetDiagonalInfo]], [[DIAMatVec]]

INTERFACE
  MODULE SUBROUTINE CSRToDIA(n, idiag, job, a, ja, ia, ndiag, diag, ioff, &
    ao, jao, iao, ind)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(INOUT) :: idiag
    !! number of diagonals to extract, at least 1 if `job` is 10 or 11.
    !! On return, it is the number of diagonals found.
    INTEGER(I4B), INTENT(IN) :: job
    !! 0 and 1 extract the diagonals given in `ioff`.
    !! 10 and 11 select the diagonals with the most elements.
    !! 1 and 11 also store the other elements in `ao`, `jao` and `iao`.
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: ndiag
    !! first dimension of `diag`, at least `n`
    REAL(DFP), INTENT(INOUT) :: diag(ndiag, idiag)
    !! Element `(i, i + ioff(j))` of `A` is stored in `diag(i, j)`.
    !! Missing elements are zero.
    INTEGER(I4B), INTENT(INOUT) :: ioff(:)
    !! offset of each diagonal.
    !! It is negative below the main diagonal.
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! elements not in `diag`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
    INTEGER(I4B), INTENT(INOUT) :: ind(:)
    !! work array.
    !! SIZE(ind) = MAX(2 * n - 1, n + 1)
  END SUBROUTINE CSRToDIA
END INTERFACE

!----------------------------------------------------------------------------
!                                                     DIAToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a diagonal matrix format to a CSR matrix
!
! Converts a matrix in diagonal format to compressed sparse row (CSR) format.
! The columns follow the order of `ioff` within each row.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `diacsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/DIAToCSR_test_1.F90)
!
! See also: [[CSRToDIA]]

INTERFACE
  MODULE SUBROUTINE DIAToCSR(n, job, idiag, diag, ndiag, ioff, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine drops elements that are exactly zero.
    !! Otherwise it keeps them.
    INTEGER(I4B), INTENT(IN) :: idiag
    !! number of diagonals
    INTEGER(I4B), INTENT(IN) :: ndiag
    !! first dimension of `diag`, at least `n`
    REAL(DFP), INTENT(IN) :: diag(ndiag, idiag)
    !! Element `(i, i + ioff(j))` of `A` is stored in `diag(i, j)`.
    INTEGER(I4B), INTENT(IN) :: ioff(:)
    !! offset of each diagonal.
    !! It is negative below the main diagonal.
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows.
    !! SIZE(a) = n * idiag is always enough.
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
  END SUBROUTINE DIAToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     BSRToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a block sparse row matrix to a CSR matrix
!
! Converts a matrix in block sparse row (BSR) format to compressed sparse row
! (CSR) format. The BSR format divides `A` into blocks of size `m * m`, and
! stores the blocks that are not zero. Column `k` of `a` holds block `k`,
! column by column. The result contains all elements of the stored blocks.
!
! Here is an example with `m = 2` and `n = 3`.
!
! ```
!  1  2 |  0  0 |  3  4
!  5  6 |  0  0 |  7  8
! ------+-------+-------
!  0  0 |  9 10 | 11 12
!  0  0 | 13 14 | 15 16
! ------+-------+-------
! 17 18 |  0  0 |  0  0
! 22 23 |  0  0 |  0  0
! ```
!
! The matrix has 5 blocks, stored as follows.
!
! ```
! a  =  1   3   9  11  17
!       5   7  13  15  22
!       2   4  10  12  18
!       6   8  14  16  23
! ja =  1   3   2   3   1
! ia =  1   3   5   6
! ```
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `bsrcsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/BSRToCSR_test_1.F90)
!
! See also: [[CSRToBSR]]

INTERFACE
  MODULE SUBROUTINE BSRToCSR(job, n, m, na, a, ja, ia, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine finds only `jao` and `iao`.
    !! Otherwise it also copies the values to `ao`.
    INTEGER(I4B), INTENT(IN) :: n
    !! number of block rows of `A`
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns of each block
    INTEGER(I4B), INTENT(IN) :: na
    !! first dimension of `a`, at least `m * m`.
    !! Not used, because `a` has assumed shape.
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! blocks of `A`, one in each column
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! block column index of each block
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each block row in `a` and `ja`, SIZE(ia) = n + 1
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n * m + 1
  END SUBROUTINE BSRToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToBSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to a block sparse row matrix
!
! Converts a matrix in compressed sparse row (CSR) format to block sparse row
! (BSR) format. [[BSRToCSR]] describes the BSR format.
!
! The matrix does not need a block structure. The routine fills each block
! with zeros where `A` has no element. The number of block rows is
! `nr = 1 + (nrow - 1) / m`.
!
! Call the routine first with `job = -1` to find the number of blocks.
!
! @warning
! The number of block columns must not exceed `nr`. The routine does not check
! this.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrbsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToBSR_test_1.F90)
!
! See also: [[BSRToCSR]], [[CSRGetBlockSize]]

INTERFACE
  MODULE SUBROUTINE CSRToBSR(job, nrow, m, na, a, ja, ia, ao, jao, iao, iw, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: job
    !! -1 finds only the number of blocks.
    !! 0 finds `jao` and `iao`.
    !! A positive value also computes the values in `ao`.
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns of each block
    INTEGER(I4B), INTENT(IN) :: na
    !! first dimension of `ao`, at least `m * m`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: ao(:, :)
    !! blocks of `A`, one in each column
    INTEGER(I4B), INTENT(INOUT) :: jao(:)
    !! block column index of each block.
    !! If `job` is -1, it is a work array of size `nr`.
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each block row in `ao` and `jao`, SIZE(iao) = nr + 1.
    !! If `job` is -1, `iao(1)` is the number of blocks.
    INTEGER(I4B), INTENT(INOUT) :: iw(:)
    !! work array, SIZE(iw) = nr
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, 1 if `m` is 0, 2 if `na` is too small
  END SUBROUTINE CSRToBSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToBND@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to LINPACK banded format
!
! Converts a matrix in compressed sparse row (CSR) format to the banded format
! of LINPACK. Column `j` of `abd` holds column `j` of `A`. Row `lowd` of `abd`
! holds the lowest diagonal. The rows above it hold the other diagonals.
!
! Here is an example with `ml = 1`, `mu = 2` and `lowd = 5`.
!
! ```
! 11 12 13  0  0  0
! 21 22 23 24  0  0
!  0 32 33 34 35  0
!  0  0 43 44 45 46
!  0  0  0 54 55 56
!  0  0  0  0 65 66
! ```
!
! The result is stored in `abd` as follows. The routine does not change the
! row marked with `x`, and sets the elements marked with `*` to zero.
!
! ```
!  x  x  x  x  x  x
!  *  * 13 24 35 46
!  * 12 23 34 45 56
! 11 22 33 44 55 66
! 21 32 43 54 65  *
! ```
!
! @note
! The banded solvers of LINPACK need `lowd = 2 * ml + mu + 1`. To use them,
! call [[CSRGetLowerUpperBandwidth]] first to find `ml` and `mu`.
! @endnote
!
! @note
! For a matrix without elements, `job = 1` sets `ml` and `mu` to `-n`. The
! routine then returns `ierr = -1` if `lowd` is 0.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrbnd`
!
! Formula:
!   $$ abd(i - j + lowd - ml, j) = a_{ij} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToBND_test_1.F90)
!
! See also: [[BNDToCSR]], [[CSRGetLowerUpperBandwidth]]

INTERFACE
  MODULE SUBROUTINE CSRToBND(n, a, ja, ia, job, abd, nabd, lowd, ml, mu, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 1, the routine computes `ml` and `mu`.
    !! Otherwise the caller must provide them.
    INTEGER(I4B), INTENT(IN) :: nabd
    !! first dimension of `abd`, at least `lowd`
    REAL(DFP), INTENT(INOUT) :: abd(nabd, n)
    !! matrix `A` in banded format
    INTEGER(I4B), INTENT(INOUT) :: lowd
    !! row of `abd` that holds the lowest diagonal.
    !! If it is 0 on entry, the routine sets it to `ml + mu + 1`.
    INTEGER(I4B), INTENT(INOUT) :: ml
    !! number of diagonals below the main diagonal
    INTEGER(I4B), INTENT(INOUT) :: mu
    !! number of diagonals above the main diagonal
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! -1 if `lowd` is negative or exceeds `nabd`.
    !! -2 if `lowd` is less than `ml + mu + 1`.
  END SUBROUTINE CSRToBND
END INTERFACE

!----------------------------------------------------------------------------
!                                                     BNDToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a LINPACK banded matrix to a CSR matrix
!
! Converts a matrix in the banded format of LINPACK to compressed sparse row
! (CSR) format. [[CSRToBND]] describes the banded format. The routine drops an
! element only if it is exactly zero.
!
! @warning
! `lowd` must be at least `ml + mu + 1`. The routine does not check this.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `bndcsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/BNDToCSR_test_1.F90)
!
! See also: [[CSRToBND]]

INTERFACE
  MODULE SUBROUTINE BNDToCSR(n, abd, nabd, lowd, ml, mu, a, ja, ia, nlen, &
    ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: nabd
    !! first dimension of `abd`, at least `lowd`
    REAL(DFP), INTENT(IN) :: abd(:, :)
    !! matrix `A` in banded format
    INTEGER(I4B), INTENT(IN) :: lowd
    !! row of `abd` that holds the lowest diagonal
    INTEGER(I4B), INTENT(IN) :: ml
    !! number of diagonals below the main diagonal
    INTEGER(I4B), INTENT(IN) :: mu
    !! number of diagonals above the main diagonal
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(INOUT) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: nlen
    !! size of `a` and `ja`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! -1 if `lowd` is less than 1 or exceeds `nabd`.
    !! If `a` and `ja` are too small, it is the row where the routine stopped.
  END SUBROUTINE BNDToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToSSK@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-10-05
! summary: Convert a symmetric CSR matrix to skyline format
!
! Converts a symmetric matrix to symmetric skyline format. The input can be in
! compressed sparse row (CSR) format or in symmetric sparse row (SSR) format.
! The routine uses only the lower triangle and the diagonal.
!
! Each row of the skyline format includes the zeros between its first nonzero
! and the diagonal. The routine does not work in place.
!
! Changes:
!
!   - 1991-02-18: Revised by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csrssk`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToSSK_test_1.F90)
!
! See also: [[SSKToSSR]], [[CSRToSSR]]

INTERFACE
  MODULE SUBROUTINE CSRToSSK(n, imod, a, ja, ia, asky, isky, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: imod
    !! 0 if `isky(i)` is the position before the start of row `i`.
    !! 1 if `isky(i)` is the start of row `i`.
    !! 2 if `isky(i)` is the end of row `i`.
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `asky`
    REAL(DFP), INTENT(INOUT) :: asky(nzmax)
    !! rows of the lower triangle, one after the other.
    !! Each row starts at its first nonzero and ends at the diagonal.
    INTEGER(I4B), INTENT(INOUT) :: isky(n + 1)
    !! position of each row in `asky`, as given by `imod`.
    !! SIZE(isky) = n + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `asky` is too small, it is the value needed for `nzmax`.
  END SUBROUTINE CSRToSSK
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SSKToSSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1989-10-05
! summary: Convert a skyline matrix to symmetric sparse row format
!
! Converts a matrix in symmetric skyline format to symmetric sparse row (SSR)
! format. [[CSRToSSK]] describes the skyline format. The routine drops an
! element only if it is exactly zero. Use [[CSRFilter]] to drop small
! elements.
!
! `ao` can be the same array as `asky`, and `iao` can be the same array as
! `isky`.
!
! Changes:
!
!   - 1991-02-18: Revised by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed the size check, and the in-place conversion
!     for `imod = 2`
!   - 2026-12-20: Renamed from `sskssr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/SSKToSSR_test_1.F90)
!
! See also: [[CSRToSSK]], [[SSRToCSR]], [[CSRFilter]]

INTERFACE
  MODULE SUBROUTINE SSKToSSR(n, imod, asky, isky, ao, jao, iao, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: imod
    !! 0 if `isky(i)` is the position before the start of row `i`.
    !! 1 if `isky(i)` is the start of row `i`.
    !! 2 if `isky(i)` is the end of row `i`.
    REAL(DFP), INTENT(IN) :: asky(:)
    !! rows of the lower triangle, one after the other.
    !! Each row starts at its first nonzero and ends at the diagonal.
    INTEGER(I4B), INTENT(IN) :: isky(n + 1)
    !! position of each row in `asky`, as given by `imod`.
    !! SIZE(isky) = n + 1
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `ao` and `jao`
    REAL(DFP), INTENT(INOUT) :: ao(nzmax)
    !! nonzero elements of the lower triangle, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jao(nzmax)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: iao(n + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = n + 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, -1 if `imod` is not 0, 1 or 2.
    !! If `ao` and `jao` are too small, it is the row where the routine
    !! stopped.
  END SUBROUTINE SSKToSSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToJAD@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to jagged diagonal format
!
! Converts a matrix in compressed sparse row (CSR) format to jagged diagonal
! (JAD) format.
!
! The routine orders the rows by length, with the longest row first. Jagged
! diagonal `j` then holds element `j` of each row that has at least `j`
! elements. The routine does not move the rows of `A`, and `iperm` gives their
! new order.
!
! A product with the JAD matrix returns its rows in the new order. Call
! [[PermuteRealVector]] with `iperm` to restore the original order.
!
! The format is described in two papers:
!
! 1. E. Anderson and Y. Saad, "Solving sparse triangular systems on parallel
!    computers", Inter. J. of High Speed Computing, Vol 1, pp. 73-96 (1989).
! 2. Y. Saad, "Krylov Subspace Methods on Supercomputers", SIAM J. on Stat.
!    Scient. Comput., volume 10, pp. 1200-1232 (1989).
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed matrices with a row longer than `nrow`
!   - 2026-12-20: Renamed from `csrjad`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToJAD_test_1.F90)
!
! See also: [[JADToCSR]], [[JADMatVec]], [[PermuteRealVector]]

INTERFACE
  MODULE SUBROUTINE CSRToJAD(nrow, a, ja, ia, idiag, iperm, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    INTEGER(I4B), INTENT(OUT) :: idiag
    !! number of jagged diagonals
    INTEGER(I4B), INTENT(OUT) :: iperm(nrow)
    !! row of `A` that is stored as row `k` of the JAD matrix
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`, stored by jagged diagonals
    INTEGER(I4B), INTENT(OUT) :: jao(:)
    !! column index of each element in `ao`.
    !! SIZE(jao) must be at least `nrow`.
    INTEGER(I4B), INTENT(INOUT) :: iao(:)
    !! start of each jagged diagonal in `ao` and `jao`.
    !! SIZE(iao) = MAX(nrow, idiag + 1)
  END SUBROUTINE CSRToJAD
END INTERFACE

!----------------------------------------------------------------------------
!                                                     JADToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a jagged diagonal matrix to a CSR matrix
!
! Converts a matrix in jagged diagonal (JAD) format to compressed sparse row
! (CSR) format. [[CSRToJAD]] describes the JAD format. The rows of the result
! are in the original order.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `jadcsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/JADToCSR_test_1.F90)
!
! See also: [[CSRToJAD]]

INTERFACE
  MODULE SUBROUTINE JADToCSR(nrow, idiag, a, ja, ia, iperm, ao, jao, iao)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: idiag
    !! number of jagged diagonals
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by jagged diagonals
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(idiag + 1)
    !! start of each jagged diagonal in `a` and `ja`,
    !! SIZE(ia) = idiag + 1
    INTEGER(I4B), INTENT(IN) :: iperm(nrow)
    !! row of `A` that is stored as row `k` of the JAD matrix
    REAL(DFP), INTENT(INOUT) :: ao(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(OUT) :: jao(:)
    !! column index of each element in `ao`.
    !! SIZE(jao) must be at least `nrow`.
    INTEGER(I4B), INTENT(INOUT) :: iao(nrow + 1)
    !! start of each row in `ao` and `jao`, SIZE(iao) = nrow + 1
  END SUBROUTINE JADToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                       CountingSortDescending@FormatsMethods
!----------------------------------------------------------------------------

!> author: Michael Heroux, Sandra Carney (Cray Research)
! date: 1990-05-09
! summary: Find the order that sorts integers from large to small
!
! Finds the permutation that sorts `ival` in decreasing order. Equal values
! keep their original order. The routine does not change `ival`.
!
! The method is the distribution counting sort. It is fast if the range from
! `ilo` to `ihi` is small. The method is described in this book:
!
! 1. D. E. Knuth, "The Art of Computer Programming, Volume 3: Sorting and
!    Searching", Addison-Wesley, 1973, pp. 78-79.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `dcsort`
!
! See also: [[CSRToJAD]]

INTERFACE
  MODULE SUBROUTINE CountingSortDescending(ival, n, icnt, indx, ilo, ihi)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of values
    INTEGER(I4B), INTENT(IN) :: ival(n)
    !! values to sort
    INTEGER(I4B), INTENT(IN) :: ilo
    !! lower bound of `ival`
    INTEGER(I4B), INTENT(IN) :: ihi
    !! upper bound of `ival`
    INTEGER(I4B), INTENT(OUT) :: icnt(ilo:ihi)
    !! work array, SIZE(icnt) = ihi - ilo + 1
    INTEGER(I4B), INTENT(INOUT) :: indx(n)
    !! position in `ival` of each value in sorted order
  END SUBROUTINE CountingSortDescending
END INTERFACE

!----------------------------------------------------------------------------
!                                                     COOToELL@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a coordinate matrix to ELLPACK format
!
! Converts a matrix in coordinate (COO) format to ELLPACK-ITPACK format. Both
! arrays have one row for each row of `A`. Short rows are filled with zeros in
! `ao`, and with the row number in `jao`.
!
! @note
! The routine uses the last column of `jao` as a work array. If `nc` is less
! than `ncmax`, this column does not hold column indices on return.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `cooell`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/COOToELL_test_1.F90)
!
! See also: [[COOToELLChecked]], [[CSRToELL]], [[ELLToCSR]]

INTERFACE
  MODULE SUBROUTINE COOToELL(job, n, nnz, a, ja, ia, ao, jao, lda, ncmax, &
    nc, ierr)
    INTEGER(I4B), INTENT(IN) :: job
    !! If `job` is 0, the routine finds only `jao`.
    !! Otherwise it also computes the values in `ao`.
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: nnz
    !! number of nonzero elements of `A`
    REAL(DFP), INTENT(IN) :: a(nnz)
    !! nonzero elements of `A`
    INTEGER(I4B), INTENT(IN) :: ja(nnz)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nnz)
    !! row index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: lda
    !! first dimension of `ao` and `jao`, at least `n`
    INTEGER(I4B), INTENT(IN) :: ncmax
    !! number of columns of `ao` and `jao`
    REAL(DFP), INTENT(INOUT) :: ao(lda, ncmax)
    !! nonzero elements of `A`.
    !! Row `i` is stored in `ao(i, 1:nc)`.
    INTEGER(I4B), INTENT(INOUT) :: jao(lda, ncmax)
    !! column index of each element in `ao`
    INTEGER(I4B), INTENT(INOUT) :: nc
    !! number of elements in the longest row of `A`
    INTEGER(I4B), INTENT(INOUT) :: ierr
    !! 0 on success, -1 if `lda` is less than `n`.
    !! If `nc` exceeds `ncmax`, it is `nc`.
  END SUBROUTINE COOToELL
END INTERFACE

!----------------------------------------------------------------------------
!                                              COOToELLChecked@FormatsMethods
!----------------------------------------------------------------------------

!> author: Ernest E. Rothman (Cornell Theory Center)
! date: 1989-06-04
! summary: Convert a coordinate matrix to ELLPACK format with checks
!
! Converts a matrix in coordinate (COO) format to ELLPACK-ITPACK format. Both
! arrays have one row for each row of `A`. Short rows are filled with zeros in
! `ac`, and with `n` in `jac`. The routine also checks for empty rows.
!
! Here is an example with `n = 4`.
!
! ```
! A = 11  0 13  0    ac = 11 13  0    jac = 1  3  4
!     21 22  0 24         22 21 24          2  1  4
!      0 32 33  0         33 32  0          3  2  4
!      0  0  0 44         44  0  0          4  4  4
! ```
!
! The elements of a row keep the order of the input. Here the input lists the
! diagonal elements first.
!
! The format is described in two guides:
!
! 1. D. R. Kincaid, T. C. Oppe, J. R. Respess, D. M. Young, "ITPACKV 2C User's
!    Guide", CNA-191, Center for Numerical Analysis, University of Texas at
!    Austin (1984).
! 2. "Engineering and Scientific Subroutine Library; Guide and Reference;
!    Release 3", SC23-0184-3, pp. 79-86.
!
! @note
! The routine reads all elements again for each row. [[COOToELL]] is faster
! for a large matrix.
! @endnote
!
! Changes:
!
!   - 1990-04-13: Checked and modified by Y. Saad
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `xcooell`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/COOToELLChecked_test_1.F90)
!
! See also: [[COOToELL]], [[CSRToELL]], [[ELLToCSR]]

INTERFACE
  MODULE SUBROUTINE COOToELLChecked(n, nnz, a, ja, ia, ac, jac, nac, ner, &
    ncmax, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    INTEGER(I4B), INTENT(IN) :: nnz
    !! number of nonzero elements of `A`
    REAL(DFP), INTENT(IN) :: a(nnz)
    !! nonzero elements of `A`
    INTEGER(I4B), INTENT(IN) :: ja(nnz)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nnz)
    !! row index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: nac
    !! first dimension of `ac` and `jac`, at least `n`
    INTEGER(I4B), INTENT(IN) :: ner
    !! number of columns of `ac` and `jac`
    REAL(DFP), INTENT(OUT) :: ac(nac, ner)
    !! nonzero elements of `A`.
    !! Row `i` is stored in `ac(i, 1:ncmax)`.
    INTEGER(I4B), INTENT(OUT) :: jac(nac, ner)
    !! column index of each element in `ac`
    INTEGER(I4B), INTENT(OUT) :: ncmax
    !! number of elements in the longest row of `A`, at least 1
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, -1 if `ner` is less than `ncmax`.
    !! 1 if a column of `ac` has only zeros (warning).
    !! 2 if a row of `ac` has only zeros (warning).
  END SUBROUTINE COOToELLChecked
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToUSS@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to unsymmetric sparse skyline format
!
! Converts a matrix in compressed sparse row (CSR) format to unsymmetric
! sparse skyline (USS) format. The USS format has three parts:
!
! 1. The diagonal, in `diag`. Missing elements are zero.
! 2. The strict lower triangle, stored by rows in `al`, `jal` and `ial`.
! 3. The strict upper triangle, stored by columns in `au`, `jau` and `iau`.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Set missing diagonal elements to zero
!   - 2026-12-20: Renamed from `csruss`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToUSS_test_1.F90)
!
! See also: [[USSToCSR]], [[CSRToSSS]]

INTERFACE
  MODULE SUBROUTINE CSRToUSS(nrow, a, ja, ia, diag, al, jal, ial, au, jau, &
    iau)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: diag(:)
    !! diagonal elements of `A`, SIZE(diag) = nrow
    REAL(DFP), INTENT(INOUT) :: al(:)
    !! nonzero elements of the strict lower triangle, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jal(:)
    !! column index of each element in `al`
    INTEGER(I4B), INTENT(INOUT) :: ial(nrow + 1)
    !! start of each row in `al` and `jal`, SIZE(ial) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: au(:)
    !! nonzero elements of the strict upper triangle, stored by columns
    INTEGER(I4B), INTENT(INOUT) :: jau(:)
    !! row index of each element in `au`
    INTEGER(I4B), INTENT(OUT) :: iau(nrow + 1)
    !! start of each column in `au` and `jau`, SIZE(iau) = nrow + 1
  END SUBROUTINE CSRToUSS
END INTERFACE

!----------------------------------------------------------------------------
!                                                     USSToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert an unsymmetric sparse skyline matrix to a CSR matrix
!
! Converts a matrix in unsymmetric sparse skyline (USS) format to compressed
! sparse row (CSR) format. [[CSRToUSS]] describes the USS format. The result
! contains all diagonal elements, including zeros.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `usscsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/USSToCSR_test_1.F90)
!
! See also: [[CSRToUSS]], [[SSSToCSR]]

INTERFACE
  MODULE SUBROUTINE USSToCSR(nrow, a, ja, ia, diag, al, jal, ial, au, jau, &
    iau)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(OUT) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: diag(:)
    !! diagonal elements of `A`, SIZE(diag) = nrow
    REAL(DFP), INTENT(IN) :: al(:)
    !! nonzero elements of the strict lower triangle, stored by rows
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! column index of each element in `al`
    INTEGER(I4B), INTENT(IN) :: ial(nrow + 1)
    !! start of each row in `al` and `jal`, SIZE(ial) = nrow + 1
    REAL(DFP), INTENT(IN) :: au(:)
    !! nonzero elements of the strict upper triangle, stored by columns
    INTEGER(I4B), INTENT(IN) :: jau(:)
    !! row index of each element in `au`
    INTEGER(I4B), INTENT(IN) :: iau(nrow + 1)
    !! start of each column in `au` and `jau`, SIZE(iau) = nrow + 1
  END SUBROUTINE USSToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToSSS@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to symmetric sparse skyline format
!
! Converts a matrix in compressed sparse row (CSR) format to symmetric sparse
! skyline (SSS) format. The values of `A` can be unsymmetric, but its pattern
! must be symmetric. The SSS format has three parts:
!
! 1. The diagonal, in `diag`. Missing elements are zero.
! 2. The strict lower triangle, stored by rows in `al`, `jal` and `ial`.
! 3. The values of the strict upper triangle, stored by columns in `au`.
!
! The routine does not check that the pattern is symmetric.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Set missing diagonal elements to zero
!   - 2026-12-20: Renamed from `csrsss`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToSSS_test_1.F90)
!
! See also: [[SSSToCSR]], [[CSRToUSS]], [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE CSRToSSS(nrow, a, ja, ia, sorted, diag, al, jal, ial, au)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    LOGICAL(LGT), INTENT(IN) :: sorted
    !! `.TRUE.` if the columns of `A` are in increasing order within each row
    REAL(DFP), INTENT(INOUT) :: diag(:)
    !! diagonal elements of `A`, SIZE(diag) = nrow
    REAL(DFP), INTENT(INOUT) :: al(:)
    !! nonzero elements of the strict lower triangle, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: jal(:)
    !! column index of each element in `al`
    INTEGER(I4B), INTENT(INOUT) :: ial(nrow + 1)
    !! start of each row in `al` and `jal`, SIZE(ial) = nrow + 1
    REAL(DFP), INTENT(INOUT) :: au(:)
    !! values of the strict upper triangle, stored by columns.
    !! Element `au(k)` is the mirror of element `al(k)`.
  END SUBROUTINE CSRToSSS
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SSSToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a symmetric sparse skyline matrix to a CSR matrix
!
! Converts a matrix in symmetric sparse skyline (SSS) format to compressed
! sparse row (CSR) format. [[CSRToSSS]] describes the SSS format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Store the column index of the diagonal elements
!   - 2026-12-20: Renamed from `ssscsr`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/SSSToCSR_test_1.F90)
!
! See also: [[CSRToSSS]], [[USSToCSR]]

INTERFACE
  MODULE SUBROUTINE SSSToCSR(nrow, a, ja, ia, diag, al, jal, ial, au)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(OUT) :: ia(nrow + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = nrow + 1
    REAL(DFP), INTENT(IN) :: diag(:)
    !! diagonal elements of `A`, SIZE(diag) = nrow
    REAL(DFP), INTENT(IN) :: al(:)
    !! nonzero elements of the strict lower triangle, stored by rows
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! column index of each element in `al`
    INTEGER(I4B), INTENT(IN) :: ial(nrow + 1)
    !! start of each row in `al` and `jal`, SIZE(ial) = nrow + 1
    REAL(DFP), INTENT(IN) :: au(:)
    !! values of the strict upper triangle, stored by columns.
    !! Element `au(k)` is the mirror of element `al(k)`.
  END SUBROUTINE SSSToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     CSRToVBR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a CSR matrix to variable block row format
!
! Converts a matrix in compressed sparse row (CSR) format to variable block
! row (VBR) format. The VBR format divides `A` into blocks of different sizes,
! and stores the blocks that are not zero.
!
! The caller can provide the block sizes. The routine can also find them, and
! then it selects blocks without zeros. This conversion is faster.
!
! The routine sorts the columns of `ja` first if they are not sorted.
!
! @note
! If the routine stops because an array is too small, it also prints a
! message.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Clear the whole work array for `job` 1 and 2
!   - 2026-12-20: Renamed from `csrvbr`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRToVBR_test_1.F90)
!
! See also: [[VBRToCSR]], [[VBRMatVec]], [[CSRGetBlockRows]],
! [[CSRGetBlockColumns]], [[MergeBlockPartitions]]

INTERFACE
  MODULE SUBROUTINE CSRToVBR(n, ia, ja, a, nr, nc, kvstr, kvstc, ib, jb, kb, &
    b, job, iwk, nkmax, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(INOUT) :: nr
    !! number of block rows.
    !! It is an input if `job` is 0.
    INTEGER(I4B), INTENT(INOUT) :: nc
    !! number of block columns.
    !! It is an input if `job` is 0.
    INTEGER(I4B), INTENT(INOUT) :: kvstr(:)
    !! first row of each block row, SIZE(kvstr) = nr + 1.
    !! It is an input if `job` is 0.
    INTEGER(I4B), INTENT(INOUT) :: kvstc(:)
    !! first column of each block column, SIZE(kvstc) = nc + 1.
    !! It is an input if `job` is 0, and can then be the same array as
    !! `kvstr`.
    INTEGER(I4B), INTENT(INOUT) :: ib(:)
    !! start of each block row in `jb` and `kb`, SIZE(ib) = nr + 1
    INTEGER(I4B), INTENT(IN) :: nkmax
    !! size of `kb`.
    !! The size of `jb` is `nkmax - 1`.
    INTEGER(I4B), INTENT(INOUT) :: jb(nkmax - 1)
    !! block column index of each block
    INTEGER(I4B), INTENT(INOUT) :: kb(nkmax)
    !! start of each block in `b`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `b`
    REAL(DFP), INTENT(INOUT) :: b(nzmax)
    !! elements of the blocks, each stored by columns
    INTEGER(I4B), INTENT(IN) :: job
    !! 0 uses the blocks given in `kvstr` and `kvstc`.
    !! 1 finds the blocks.
    !! 2 finds blocks with the same partition for rows and columns.
    INTEGER(I4B), INTENT(INOUT) :: iwk(:)
    !! work array.
    !! SIZE(iwk) = number of columns of `A` + MAX(nc, 1)
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! 1 if `jb` and `kb` are too small.
    !! 2 if `b` is too small.
    !! 3 if `job` is 2, and the last nonzero column is not column `n`.
  END SUBROUTINE CSRToVBR
END INTERFACE

!----------------------------------------------------------------------------
!                                                     VBRToCSR@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Convert a variable block row matrix to a CSR matrix
!
! Converts a matrix in variable block row (VBR) format to compressed sparse
! row (CSR) format. [[CSRToVBR]] describes the VBR format. The result contains
! all elements of the stored blocks, including zeros.
!
! The columns of the result are sorted if the blocks in each block row are
! sorted.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Check the size of `ja` before writing to it
!   - 2026-12-20: Renamed from `vbrcsr`
!   - 2026-12-20: Write the output with `Display`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/VBRToCSR_test_1.F90)
!
! See also: [[CSRToVBR]], [[VBRMatVec]]

INTERFACE
  MODULE SUBROUTINE VBRToCSR(ia, ja, a, nr, kvstr, kvstc, ib, jb, kb, b, &
    nzmax, ierr)
    INTEGER(I4B), INTENT(INOUT) :: ia(:)
    !! start of each row in `a` and `ja`
    INTEGER(I4B), INTENT(INOUT) :: ja(:)
    !! column index of each element in `a`
    REAL(DFP), INTENT(INOUT) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: nr
    !! number of block rows
    INTEGER(I4B), INTENT(IN) :: kvstr(nr + 1)
    !! first row of each block row, SIZE(kvstr) = nr + 1
    INTEGER(I4B), INTENT(IN) :: kvstc(:)
    !! first column of each block column, SIZE(kvstc) = nc + 1
    INTEGER(I4B), INTENT(IN) :: ib(nr + 1)
    !! start of each block row in `jb` and `kb`, SIZE(ib) = nr + 1
    INTEGER(I4B), INTENT(IN) :: jb(:)
    !! block column index of each block
    INTEGER(I4B), INTENT(IN) :: kb(:)
    !! start of each block in `b`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! size of `a`, `ja` and `b`
    REAL(DFP), INTENT(IN) :: b(nzmax)
    !! elements of the blocks, each stored by columns
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success.
    !! If `a` is too small, it is minus the row where the routine stopped.
  END SUBROUTINE VBRToCSR
END INTERFACE

!----------------------------------------------------------------------------
!                                                  CSRIsSorted@FormatsMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 2026-12-19
! summary: Check if the columns of a CSR matrix are sorted
!
! Checks that the column indices are in increasing order within each row. If a
! row contains the same column twice, the matrix is not sorted.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `csorted`
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRIsSorted_test_1.F90)
!
! See also: [[CSRSort]]

INTERFACE
  MODULE SUBROUTINE CSRIsSorted(n, ia, ja, sorted)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    INTEGER(I4B), INTENT(IN) :: ia(n + 1)
    !! start of each row in `ja`, SIZE(ia) = n + 1
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element
    LOGICAL(LGT), INTENT(INOUT) :: sorted
    !! `.TRUE.` if each row is sorted
  END SUBROUTINE CSRIsSorted
END INTERFACE

END MODULE Sparsekit_FormatsMethods

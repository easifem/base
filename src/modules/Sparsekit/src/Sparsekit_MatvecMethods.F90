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
! summary: Matrix-vector products and triangular solves
!
! The code is in the submodule `Sparsekit_MatvecMethods@Methods.F90`.
!
! Changes:
!
!   - 2026-12-20: Moved from the module `Sparsekit`

MODULE Sparsekit_MatvecMethods
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: CSRMatVec
PUBLIC :: MSRMatVec
PUBLIC :: CSRTransposeMatVec
PUBLIC :: CSRRectTransposeMatVec
PUBLIC :: ELLMatVec
PUBLIC :: DIAMatVec
PUBLIC :: JADMatVec
PUBLIC :: VBRMatVec
PUBLIC :: CSRUnitLowerSolve
PUBLIC :: MSRLowerSolve
PUBLIC :: CSCUnitLowerSolve
PUBLIC :: MSCLowerSolve
PUBLIC :: MSRLevelLowerSolve
PUBLIC :: CSRUnitUpperSolve
PUBLIC :: MSRUpperSolve
PUBLIC :: CSCUnitUpperSolve
PUBLIC :: MSCUpperSolve

!----------------------------------------------------------------------------
!                                                     CSRMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Matrix-vector product for a CSR matrix
!
! Computes `y = A * x` for a matrix `A` in compressed sparse row (CSR)
! format. `A` can be rectangular.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amux`
!
! Formula:
!   $$ y_i = \sum_{j} a_{ij} x_j, \quad i = 1, \dots, n $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRMatVec_test_1.F90)
!
! See also: [[CSRTransposeMatVec]], [[MSRMatVec]]

INTERFACE
  MODULE SUBROUTINE CSRMatVec(n, x, y, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, SIZE(x) = number of columns of `A`
    REAL(DFP), INTENT(OUT) :: y(:)
    !! product `A * x`, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
  END SUBROUTINE CSRMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                     MSRMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Matrix-vector product for an MSR matrix
!
! Computes `y = A * x` for a matrix `A` in modified sparse row (MSR)
! format. This format stores the main diagonal separately from the other
! elements. [[CSRToMSR]] converts a CSR matrix to MSR format.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amuxms`
!
! Formula:
!   $$ y_i = a_{ii} x_i + \sum_{j \ne i} a_{ij} x_j, \quad i = 1, \dots, n $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRMatVec_test_1.F90)
!
! See also: [[CSRMatVec]], [[CSRToMSR]]

INTERFACE
  MODULE SUBROUTINE MSRMatVec(n, x, y, a, ja)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, SIZE(x) = number of columns of `A`
    REAL(DFP), INTENT(OUT) :: y(:)
    !! product `A * x`, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: a(:)
    !! `a(1:n)` holds the diagonal of `A`.
    !! The entries from `a(n + 2)` on are the off-diagonal elements.
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! `ja(1:n + 1)` points to the start of each row in `a` and `ja`.
    !! The rest holds the column indices.
  END SUBROUTINE MSRMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                            CSRTransposeMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Transposed matrix-vector product for a square CSR matrix
!
! Computes `y = TRANSPOSE(A) * x` for a square matrix `A` in compressed
! sparse row (CSR) format.
!
! The same arrays describe `TRANSPOSE(A)` in compressed sparse column (CSC)
! format. The routine is also the product `y = B * x` for a CSC matrix `B`.
!
! @note
! `A` must be square. Use [[CSRRectTransposeMatVec]] for a rectangular matrix.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `atmux`
!
! Formula:
!   $$ y_j = \sum_{i=1}^{n} a_{ij} x_i, \quad j = 1, \dots, n $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRTransposeMatVec_test_1.F90)
!
! See also: [[CSRRectTransposeMatVec]], [[CSRMatVec]]

INTERFACE
  MODULE SUBROUTINE CSRTransposeMatVec(n, x, y, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, SIZE(x) = n
    REAL(DFP), INTENT(OUT) :: y(:)
    !! product `TRANSPOSE(A) * x`, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
  END SUBROUTINE CSRTransposeMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                        CSRRectTransposeMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Transposed matrix-vector product for a rectangular CSR matrix
!
! Computes `y = TRANSPOSE(A) * x` for a matrix `A` in compressed sparse row
! (CSR) format. `A` has `n` rows and `m` columns.
!
! The same arrays describe `TRANSPOSE(A)` in compressed sparse column (CSC)
! format. The routine is also the product `y = B * x` for a CSC matrix `B`
! with `m` rows and `n` columns.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `atmuxr`
!
! Formula:
!   $$ y_j = \sum_{i=1}^{n} a_{ij} x_i, \quad j = 1, \dots, m $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRRectTransposeMatVec_test_1.F90)
!
! See also: [[CSRTransposeMatVec]], [[CSRMatVec]]

INTERFACE
  MODULE SUBROUTINE CSRRectTransposeMatVec(m, n, x, y, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of columns of `A`
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, SIZE(x) = n
    REAL(DFP), INTENT(OUT) :: y(:)
    !! product `TRANSPOSE(A) * x`, SIZE(y) = m
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero elements of `A`, stored by rows
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, SIZE(ia) = n + 1
  END SUBROUTINE CSRRectTransposeMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ELLMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Matrix-vector product for an ELL matrix
!
! Computes `y = A * x` for a matrix `A` in Ellpack/Itpack (ELL) format.
! This format stores the same number of elements for every row. It pads
! shorter rows with zeros. [[CSRToELL]] converts a CSR matrix to ELL format.
!
! @note
! The padding is also read. Its column indices must be valid indices of `x`.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amuxe`
!
! Formula:
!   $$ y_i = \sum_{k=1}^{ncol} a(i,k) \, x_{ja(i,k)}, \quad i = 1, \dots, n $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/ELLMatVec_test_1.F90)
!
! See also: [[CSRMatVec]], [[CSRToELL]]

INTERFACE
  MODULE SUBROUTINE ELLMatVec(n, x, y, na, ncol, a, ja)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: x(n)
    !! input vector, SIZE(x) = n
    REAL(DFP), INTENT(OUT) :: y(n)
    !! product `A * x`, SIZE(y) = n
    INTEGER(I4B), INTENT(IN) :: na
    !! first dimension of `a` and `ja`, at least `n`.
    !! Not used, because `a` and `ja` have assumed shape
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns in use in `a` and `ja`
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! `a(i, 1:ncol)` holds the elements of row `i`
    INTEGER(I4B), INTENT(IN) :: ja(:, :)
    !! `ja(i, 1:ncol)` holds the column indices of row `i`
  END SUBROUTINE ELLMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                     DIAMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Matrix-vector product for a DIA matrix
!
! Computes `y = A * x` for a square matrix `A` in diagonal (DIA) format.
! This format stores whole diagonals of the matrix. [[CSRToDIA]] converts a
! CSR matrix to DIA format.
!
! Entries of `diag` that fall outside the matrix are not read.
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amuxd`
!
! Formula:
!   $$ y_i = \sum_{k=1}^{idiag} diag(i,k) \, x_{i + ioff(k)} $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/DIAMatVec_test_1.F90)
!
! See also: [[CSRMatVec]], [[CSRToDIA]]

INTERFACE
  MODULE SUBROUTINE DIAMatVec(n, x, y, diag, ndiag, idiag, ioff)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows and columns of `A`
    REAL(DFP), INTENT(IN) :: x(n)
    !! input vector, SIZE(x) = n
    REAL(DFP), INTENT(OUT) :: y(n)
    !! product `A * x`, SIZE(y) = n
    INTEGER(I4B), INTENT(IN) :: ndiag
    !! first dimension of `diag`, at least `n`
    INTEGER(I4B), INTENT(IN) :: idiag
    !! number of stored diagonals
    REAL(DFP), INTENT(IN) :: diag(ndiag, idiag)
    !! `diag(i, k)` holds the element `A(i, i + ioff(k))`
    INTEGER(I4B), INTENT(IN) :: ioff(idiag)
    !! offset of each diagonal from the main diagonal.
    !! Positive offsets are above the main diagonal.
  END SUBROUTINE DIAMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                     JADMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Matrix-vector product for a JAD matrix
!
! Multiplies a matrix in jagged diagonal (JAD) format by a vector. This
! format sorts the rows by decreasing number of elements. [[CSRToJAD]]
! converts a CSR matrix to JAD format.
!
! @warning
! The routine returns `y` in the sorted row order. To restore the
! original order, call `PermuteRealVector(n, y, iperm)`. The permutation
! `iperm` comes from [[CSRToJAD]].
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `amuxj`
!
! Formula:
!   $$ y_i = \sum_{j} a_{p(i) j} x_j, \quad p = iperm $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/JADMatVec_test_1.F90)
!
! See also: [[CSRMatVec]], [[CSRToJAD]], [[PermuteRealVector]]

INTERFACE
  MODULE SUBROUTINE JADMatVec(n, x, y, jdiag, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of `A`
    REAL(DFP), INTENT(IN) :: x(n)
    !! input vector, SIZE(x) = n
    REAL(DFP), INTENT(OUT) :: y(n)
    !! product in the sorted row order, SIZE(y) = n
    INTEGER(I4B), INTENT(IN) :: jdiag
    !! number of jagged diagonals
    REAL(DFP), INTENT(IN) :: a(:)
    !! jagged diagonals, stored one after the other
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each element in `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each jagged diagonal in `a` and `ja`, SIZE(ia) = jdiag + 1
  END SUBROUTINE JADMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                                     VBRMatVec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Matrix-vector product for a VBR matrix
!
! Computes `b = A * x` for a matrix `A` in variable block row (VBR) format.
! This format stores dense blocks, which can have different sizes.
! [[CSRToVBR]] converts a CSR matrix to VBR format. `A` can be rectangular.
!
! The routine reads the blocks in the order in which they are stored. It
! does not need the block pointer array `kb` returned by [[CSRToVBR]].
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-19: Fixed the result for rectangular matrices
!   - 2026-12-20: Renamed from `vbrmv`
!
! Formula:
!   $$ b_I = \sum_{J} A_{IJ} x_J, \quad I = 1, \dots, nr $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/VBRMatVec_test_1.F90)
!
! See also: [[CSRMatVec]], [[CSRToVBR]]

INTERFACE
  MODULE SUBROUTINE VBRMatVec(nr, nc, ia, ja, a, kvstr, kvstc, x, b)
    INTEGER(I4B), INTENT(IN) :: nr
    !! number of block rows
    INTEGER(I4B), INTENT(IN) :: nc
    !! number of block columns
    INTEGER(I4B), INTENT(IN) :: ia(nr + 1)
    !! start of each block row in `ja`
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! block column index of each block
    REAL(DFP), INTENT(IN) :: a(:)
    !! elements of the blocks.
    !! Each block is stored by columns.
    INTEGER(I4B), INTENT(IN) :: kvstr(nr + 1)
    !! first row of each block row, SIZE(kvstr) = nr + 1
    INTEGER(I4B), INTENT(IN) :: kvstc(nc + 1)
    !! first column of each block column, SIZE(kvstc) = nc + 1
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, SIZE(x) = number of columns of `A`
    REAL(DFP), INTENT(OUT) :: b(:)
    !! product `A * x`, SIZE(b) = number of rows of `A`
  END SUBROUTINE VBRMatVec
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSRUnitLowerSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a unit lower triangular system in CSR format
!
! Solves `L * x = y` by forward substitution. `L` is a unit lower triangular
! matrix in compressed sparse row (CSR) format.
!
! @note
! The routine takes the diagonal of `L` as one. The arrays must not contain
! it.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `lsol`
!
! Formula:
!   $$ x_k = y_k - \sum_{j<k} l_{kj} x_j $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRUnitLowerSolve_test_1.F90)
!
! See also: [[MSRLowerSolve]], [[CSCUnitLowerSolve]], [[CSRUnitUpperSolve]]

INTERFACE
  MODULE SUBROUTINE CSRUnitLowerSolve(n, x, y, al, jal, ial)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system; must be at least 1
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: al(:)
    !! off-diagonal elements of `L`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! column index of each element in `al`
    INTEGER(I4B), INTENT(IN) :: ial(n + 1)
    !! start of each row in `al` and `jal`, SIZE(ial) = n + 1
  END SUBROUTINE CSRUnitLowerSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                                 MSRLowerSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a lower triangular system in MSR format
!
! Solves `L * x = y` by forward substitution. `L` is a lower triangular
! matrix in modified sparse row (MSR) format.
!
! @warning
! The diagonal must already be inverted. If it is not, set
! `al(1:n) = 1.0 / al(1:n)` before the call.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `ldsol`
!
! Formula:
!   $$ x_k = \frac{1}{l_{kk}} \Bigl( y_k - \sum_{j<k} l_{kj} x_j \Bigr) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRLowerSolve_test_1.F90)
!
! See also: [[CSRUnitLowerSolve]], [[MSCLowerSolve]],
! [[MSRLevelLowerSolve]], [[MSRUpperSolve]]

INTERFACE
  MODULE SUBROUTINE MSRLowerSolve(n, x, y, al, jal)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system; must be at least 1
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: al(:)
    !! `al(1:n)` holds the inverted diagonal.
    !! The entries from `al(n + 2)` on are the off-diagonal elements.
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! `jal(1:n + 1)` points to the start of each row in `al` and `jal`.
    !! The rest holds the column indices.
  END SUBROUTINE MSRLowerSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSCUnitLowerSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a unit lower triangular system in CSC format
!
! Solves `L * x = y` by forward substitution. `L` is a unit lower triangular
! matrix in compressed sparse column (CSC) format.
!
! @note
! The routine takes the diagonal of `L` as one. The arrays must not contain
! it.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `lsolc`
!
! Formula:
!   $$ x_k = y_k - \sum_{j<k} l_{kj} x_j $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCUnitLowerSolve_test_1.F90)
!
! See also: [[CSRUnitLowerSolve]], [[MSCLowerSolve]], [[CSCUnitUpperSolve]]

INTERFACE
  MODULE SUBROUTINE CSCUnitLowerSolve(n, x, y, al, jal, ial)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system
    REAL(DFP), INTENT(OUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: al(:)
    !! off-diagonal elements of `L`, stored by columns
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! row index of each element in `al`
    INTEGER(I4B), INTENT(IN) :: ial(:)
    !! start of each column in `al` and `jal`, SIZE(ial) = n + 1
  END SUBROUTINE CSCUnitLowerSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                                 MSCLowerSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a lower triangular system in MSC format
!
! Solves `L * x = y` by forward substitution. `L` is a lower triangular
! matrix in modified sparse column (MSC) format.
!
! @warning
! The diagonal must already be inverted. If it is not, set
! `al(1:n) = 1.0 / al(1:n)` before the call.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `ldsolc`
!
! Formula:
!   $$ x_k = \frac{1}{l_{kk}} \Bigl( y_k - \sum_{j<k} l_{kj} x_j \Bigr) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSCLowerSolve_test_1.F90)
!
! See also: [[MSRLowerSolve]], [[CSCUnitLowerSolve]], [[MSCUpperSolve]]

INTERFACE
  MODULE SUBROUTINE MSCLowerSolve(n, x, y, al, jal)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system
    REAL(DFP), INTENT(OUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: al(:)
    !! `al(1:n)` holds the inverted diagonal.
    !! The entries from `al(n + 2)` on are the off-diagonal elements.
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! `jal(1:n + 1)` points to the start of each column in `al` and `jal`.
    !! The rest holds the row indices.
  END SUBROUTINE MSCLowerSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                            MSRLevelLowerSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a lower triangular system in MSR format by levels
!
! Solves `L * x = y` by forward substitution with level scheduling. `L` is a
! lower triangular matrix in modified sparse row (MSR) format.
!
! A level is a set of rows that do not depend on each other. The levels are
! solved in order. The rows of one level could be solved in parallel, but
! this routine solves them one by one. [[CSRGetLowerLevels]] computes the
! levels.
!
! @warning
! The diagonal must already be inverted. If it is not, set
! `al(1:n) = 1.0 / al(1:n)` before the call.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `ldsoll`
!
! Formula:
!   $$ x_k = \frac{1}{l_{kk}} \Bigl( y_k - \sum_{j<k} l_{kj} x_j \Bigr) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRLevelLowerSolve_test_1.F90)
!
! See also: [[MSRLowerSolve]], [[CSRGetLowerLevels]]

INTERFACE
  MODULE SUBROUTINE MSRLevelLowerSolve(n, x, y, al, jal, nlev, lev, ilev)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: al(:)
    !! `al(1:n)` holds the inverted diagonal.
    !! The entries from `al(n + 2)` on are the off-diagonal elements.
    INTEGER(I4B), INTENT(IN) :: jal(:)
    !! `jal(1:n + 1)` points to the start of each row in `al` and `jal`.
    !! The rest holds the column indices.
    INTEGER(I4B), INTENT(IN) :: nlev
    !! number of levels
    INTEGER(I4B), INTENT(IN) :: lev(n)
    !! row numbers, listed level by level
    INTEGER(I4B), INTENT(IN) :: ilev(nlev + 1)
    !! start of each level in `lev`.
    !! Level `i` has the rows `lev(ilev(i):ilev(i + 1) - 1)`.
  END SUBROUTINE MSRLevelLowerSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSRUnitUpperSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a unit upper triangular system in CSR format
!
! Solves `U * x = y` by backward substitution. `U` is a unit upper triangular
! matrix in compressed sparse row (CSR) format.
!
! @note
! The routine takes the diagonal of `U` as one. The arrays must not contain
! it.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `usol`
!
! Formula:
!   $$ x_k = y_k - \sum_{j>k} u_{kj} x_j $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSRUnitUpperSolve_test_1.F90)
!
! See also: [[MSRUpperSolve]], [[CSCUnitUpperSolve]], [[CSRUnitLowerSolve]]

INTERFACE
  MODULE SUBROUTINE CSRUnitUpperSolve(n, x, y, au, jau, iau)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system; must be at least 1
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: au(:)
    !! off-diagonal elements of `U`, stored by rows
    INTEGER(I4B), INTENT(IN) :: jau(:)
    !! column index of each element in `au`
    INTEGER(I4B), INTENT(IN) :: iau(n + 1)
    !! start of each row in `au` and `jau`, SIZE(iau) = n + 1
  END SUBROUTINE CSRUnitUpperSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                                 MSRUpperSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve an upper triangular system in MSR format
!
! Solves `U * x = y` by backward substitution. `U` is an upper triangular
! matrix in modified sparse row (MSR) format.
!
! @warning
! The diagonal must already be inverted. If it is not, set
! `au(1:n) = 1.0 / au(1:n)` before the call.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `udsol`
!
! Formula:
!   $$ x_k = \frac{1}{u_{kk}} \Bigl( y_k - \sum_{j>k} u_{kj} x_j \Bigr) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSRUpperSolve_test_1.F90)
!
! See also: [[CSRUnitUpperSolve]], [[MSCUpperSolve]], [[MSRLowerSolve]]

INTERFACE
  MODULE SUBROUTINE MSRUpperSolve(n, x, y, au, jau)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system; must be at least 1
    REAL(DFP), INTENT(INOUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: au(:)
    !! `au(1:n)` holds the inverted diagonal.
    !! The entries from `au(n + 2)` on are the off-diagonal elements.
    INTEGER(I4B), INTENT(IN) :: jau(:)
    !! `jau(1:n + 1)` points to the start of each row in `au` and `jau`.
    !! The rest holds the column indices.
  END SUBROUTINE MSRUpperSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                             CSCUnitUpperSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve a unit upper triangular system in CSC format
!
! Solves `U * x = y` by backward substitution. `U` is a unit upper triangular
! matrix in compressed sparse column (CSC) format.
!
! @note
! The routine takes the diagonal of `U` as one. The arrays must not contain
! it.
! @endnote
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `usolc`
!
! Formula:
!   $$ x_k = y_k - \sum_{j>k} u_{kj} x_j $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/CSCUnitUpperSolve_test_1.F90)
!
! See also: [[CSRUnitUpperSolve]], [[MSCUpperSolve]], [[CSCUnitLowerSolve]]

INTERFACE
  MODULE SUBROUTINE CSCUnitUpperSolve(n, x, y, au, jau, iau)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system
    REAL(DFP), INTENT(OUT) :: x(:)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(:)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: au(:)
    !! off-diagonal elements of `U`, stored by columns
    INTEGER(I4B), INTENT(IN) :: jau(:)
    !! row index of each element in `au`
    INTEGER(I4B), INTENT(IN) :: iau(:)
    !! start of each column in `au` and `jau`, SIZE(iau) = n + 1
  END SUBROUTINE CSCUnitUpperSolve
END INTERFACE

!----------------------------------------------------------------------------
!                                                 MSCUpperSolve@MatvecMethods
!----------------------------------------------------------------------------

!> author: Y. Saad
! date: 1991-11-18
! summary: Solve an upper triangular system in MSC format
!
! Solves `U * x = y` by backward substitution. `U` is an upper triangular
! matrix in modified sparse column (MSC) format.
!
! @warning
! The diagonal must already be inverted. If it is not, set
! `au(1:n) = 1.0 / au(1:n)` before the call.
! @endwarning
!
! Changes:
!
!   - 2026-12-13: Ported to modern Fortran
!   - 2026-12-20: Renamed from `udsolc`
!
! Formula:
!   $$ x_k = \frac{1}{u_{kk}} \Bigl( y_k - \sum_{j>k} u_{kj} x_j \Bigr) $$
!
! Examples
!
! - [test 1](|base|Sparsekit/examples/MSCUpperSolve_test_1.F90)
!
! See also: [[MSRUpperSolve]], [[CSCUnitUpperSolve]], [[MSCLowerSolve]]

INTERFACE
  MODULE SUBROUTINE MSCUpperSolve(n, x, y, au, jau)
    INTEGER(I4B), INTENT(IN) :: n
    !! order of the system
    REAL(DFP), INTENT(OUT) :: x(n)
    !! solution, SIZE(x) = n
    REAL(DFP), INTENT(IN) :: y(n)
    !! right-hand side, SIZE(y) = n
    REAL(DFP), INTENT(IN) :: au(:)
    !! `au(1:n)` holds the inverted diagonal.
    !! The entries from `au(n + 2)` on are the off-diagonal elements.
    INTEGER(I4B), INTENT(IN) :: jau(:)
    !! `jau(1:n + 1)` points to the start of each column in `au` and `jau`.
    !! The rest holds the row indices.
  END SUBROUTINE MSCUpperSolve
END INTERFACE

END MODULE Sparsekit_MatvecMethods

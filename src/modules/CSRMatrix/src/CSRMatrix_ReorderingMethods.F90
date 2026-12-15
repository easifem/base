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

MODULE CSRMatrix_ReorderingMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_, SparseMatrixReOrdering_
IMPLICIT NONE
PRIVATE

PUBLIC :: NestedDissect
PUBLIC :: Display
PUBLIC :: Permute

!----------------------------------------------------------------------------
!                                             NestedDissect@ReoderingMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Computes a nested dissection ordering of a CSR matrix with Metis
!
! Computes a fill-reducing ordering of the rows and columns of `csrMat`.
! It stores the ordering in `reorder`.
!
! The routine uses the sparsity pattern of `csrMat` and ignores diagonal
! entries. It sets `reorder%name` to `"NodeND"`. It allocates
! `reorder%PERM` and `reorder%IPERM` with one entry per row.
!
! `csrMat` must be square, and its sparsity pattern must be symmetric:
! if `(i, j)` is stored, `(j, i)` must be stored too. Metis reads the
! pattern as an undirected graph. The routine does not check the
! symmetry. Debug builds check that the matrix is square; they write an
! error message to `stderr` and return without an ordering otherwise.
!
! @note
! The routine needs `easifemBase` built with `USE_METIS`. Otherwise it
! writes an error message to `stderr` and stops the program.
! @endnote
!
! Changes:
!
! - Debug check of a square matrix; messages go to `stderr`
!   (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/NestedDissect_test_1.F90)
!
! See also: [[csrMat_Permute2]]

INTERFACE
  MODULE SUBROUTINE csrMat_NestedDissect(reorder, csrMat)
    TYPE(SparseMatrixReOrdering_), INTENT(INOUT) :: reorder
    !! the computed ordering; the routine reallocates `PERM` and `IPERM`
    TYPE(CSRMatrix_), INTENT(IN) :: csrMat
    !! square matrix with a symmetric sparsity pattern
  END SUBROUTINE csrMat_NestedDissect
END INTERFACE

INTERFACE NestedDissect
  MODULE PROCEDURE csrMat_NestedDissect
END INTERFACE NestedDissect

!----------------------------------------------------------------------------
!                                                   Display@ReorderingMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Displays the content of a `SparseMatrixReOrdering_`
!
! Prints `msg`, then the name of the ordering, then `PERM` and `IPERM`
! with all their entries, as two columns side by side.
! All lines go to `unitNo`.
!
! Changes:
!
! - 2026-12-08: The generic `Display` of this module is now public.
!   Before, user code could not call this routine.
! - 2026-12-08: The routine prints `msg` and writes the name to
!   `unitNo`. Before, it ignored `msg` and wrote the name to the
!   standard output.
! - 2026-12-15: The titles `PERM=` and `IPERM=` are above the columns.
!   Before, they were on the left.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Display_test_3.F90)
! - [test 4](|base|CSRMatrix/examples/Display_test_4.F90)
!
! See also: [[csrMat_NestedDissect]]

INTERFACE
  MODULE SUBROUTINE csrMat_reorderDisplay(obj, msg, unitNo)
    TYPE(SparseMatrixReOrdering_), INTENT(IN) :: obj
    !! the ordering to display
    CHARACTER(*), INTENT(IN) :: msg
    !! title message, printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! output unit, default is the standard output
  END SUBROUTINE csrMat_reorderDisplay
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE csrMat_reorderDisplay
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                   Permute@ReorderingMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Reorders the rows and columns of a CSR matrix
!
! Returns a copy of `obj` with rows and columns reordered, values included.
! Row `i` of `obj` becomes row `rowPERM%IPERM(i)` of the result.
! Column `j` of `obj` becomes column `colPERM%IPERM(j)` of the result.
! Thus row `i` of the result is row `rowPERM%PERM(i)` of `obj`.
!
! Changes:
!
! - 2026-12-08: The generic `Permute` of this module is now public.
!   Before, user code could not call this routine.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/Permute_test_4.F90)
!
! See also: [[csrMat_NestedDissect]], [[obj_permute]]

INTERFACE
  MODULE FUNCTION csrMat_Permute2(obj, rowPERM, colPERM) RESULT(Ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the matrix to reorder
    TYPE(SparseMatrixReOrdering_), INTENT(IN) :: rowPERM
    !! row ordering
    TYPE(SparseMatrixReOrdering_), INTENT(IN) :: colPERM
    !! column ordering
    TYPE(CSRMatrix_) :: ans
    !! the reordered matrix
  END FUNCTION csrMat_Permute2
END INTERFACE

INTERFACE Permute
  MODULE PROCEDURE csrMat_Permute2
END INTERFACE Permute
END MODULE CSRMatrix_ReorderingMethods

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
! date: 2026-12-23
! summary: Preconditioners of a CSR matrix

MODULE CSRMatrix_PreconditionMethods
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: CSRPrecondition_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: ApplyPrecondition
PUBLIC :: DEALLOCATE
PUBLIC :: SetPrecondition

!----------------------------------------------------------------------------
!                                       SetPrecondition@PreconditionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Compute the preconditioner of a matrix
!
! Computes factors `L U` that approximate `obj`, and stores them in
! `precond`. The factors are incomplete LU factors, or they come from the
! Jacobi or the symmetric successive over-relaxation (SSOR) method. The
! routine first removes the old content of `precond`. It does not change
! `obj`.
!
! `name` selects the kind of the factors. Each kind uses these options and
! ignores the others.
!
! | `name` | Options |
! | --- | --- |
! | `TypePrecondOpt%ilut` | `lfil`, `droptol` |
! | `TypePrecondOpt%ilutp` | `lfil`, `droptol`, `permtol`, `mbloc` |
! | `TypePrecondOpt%ilud` | `alpha`, `droptol` |
! | `TypePrecondOpt%iludp` | `alpha`, `droptol`, `permtol`, `mbloc` |
! | `TypePrecondOpt%iluk` | `lfil` |
! | `TypePrecondOpt%ilu0` | none |
! | `TypePrecondOpt%milu0` | none |
! | `TypePrecondOpt%jacobi` | `isPositive` |
! | `TypePrecondOpt%ssor` | `omega`, `isPositive` |
!
! ILU0 and MILU0 need sorted columns and all diagonal entries. If the
! columns of `obj` are not sorted, the routine sorts a copy.
!
! Jacobi and SSOR also need all diagonal entries, but no sorted columns. They
! are the fastest to compute. For Jacobi, `M` is the diagonal `D` of the
! matrix. SSOR also uses the lower part `E` and the upper part `F`, without
! the diagonal. If the matrix is symmetric, `M` is symmetric too.
!
! [[CSRMatrix_MINRES]] needs a symmetric positive definite `M`, but its matrix
! can be indefinite. Set `isPositive` to true in this case. Then Jacobi and
! SSOR use a positive diagonal `D`:
!
! - The absolute value of the diagonal entry, if it is not zero.
! - The sum of `A(i,j)^2 / |A(j,j)|` in the other rows, over all `j` with a
!   diagonal entry that is not zero. For a saddle point problem, this is the
!   diagonal of an approximate Schur complement. If the sum is zero too,
!   `ierr` is the number of this row.
!
! If the routine fails, `precond` is empty and `ierr` has one of these
! values.
!
! | `ierr` | Meaning |
! | --- | --- |
! | positive | zero pivot, zero diagonal or no diagonal entry in this row |
! | -1 | the column numbers of `obj` are wrong |
! | -2 | the factors are too large |
! | -4 | `lfil` is negative, `mbloc` is less than 1, or `omega` is wrong |
! | -5 | `obj` has a zero row, or ILUK found a zero pivot |
! | -6 | `obj` is not square |
! | -7 | `name` is not one of the kinds in the first table |
!
! @warning
! If `ierr` is absent, a failure prints an error and stops the program.
! @endwarning
!
! Formula:
!   $$ A \approx M = L U $$
!
! For SSOR:
!   $$ M = \frac{1}{\omega (2 - \omega)} (D + \omega E) D^{-1}
!   (D + \omega F) $$
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetPrecondition_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/SetPrecondition_test_2.F90)
! - [test 3](|base|CSRMatrix/examples/SetPrecondition_test_3.F90)
! - [test 4](|base|CSRMatrix/examples/SetPrecondition_test_4.F90)
!
! See also: [[ApplyPrecondition]], [[CSRPrecondition_]]

INTERFACE SetPrecondition
  MODULE SUBROUTINE obj_SetPrecondition(obj, precond, name, lfil, droptol, &
                                        permtol, mbloc, alpha, ierr, &
                                        omega, isPositive)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square matrix
    TYPE(CSRPrecondition_), INTENT(INOUT) :: precond
    !! preconditioner of `obj`
    INTEGER(I4B), INTENT(IN) :: name
    !! kind of the preconditioner, a component of `TypePrecondOpt`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: lfil
    !! ILUT and ILUTP keep this many entries in each row of `L` and `U`.
    !! For ILUK, it is the largest level of fill. Default 5
    REAL(DFP), OPTIONAL, INTENT(IN) :: droptol
    !! drop tolerance, default 0.005
    REAL(DFP), OPTIONAL, INTENT(IN) :: permtol
    !! tolerance for swapping two columns, default 0.1.
    !! With 0 there is no swap.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: mbloc
    !! size of the diagonal blocks that limit the swaps, default 10
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! part of the dropped entries to add to the diagonal, default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ierr
    !! 0 on success, see the table above
    REAL(DFP), OPTIONAL, INTENT(IN) :: omega
    !! relaxation factor of SSOR, more than 0 and less than 2, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isPositive
    !! if true, Jacobi and SSOR use a positive diagonal, default false
  END SUBROUTINE obj_SetPrecondition
END INTERFACE SetPrecondition

!----------------------------------------------------------------------------
!                                     ApplyPrecondition@PreconditionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Solve a system with the preconditioner
!
! Solves `M sol = rhs`. Here `M` is the approximation of the matrix that
! [[SetPrecondition]] computed. If `isTranspose` is true, it solves
! `M^T sol = rhs`.
!
! ILUTP and ILUDP swap the columns of the matrix. The routine undoes the
! swaps, so `sol` and `rhs` always have the numbering of the matrix.
!
! @note
! If `precond` is not ready, or if a size is wrong, the routine prints an
! error and does not change `sol`.
! @endnote
!
! Formula:
!   $$ M = L U P^T $$
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/ApplyPrecondition_test_1.F90)
!
! See also: [[SetPrecondition]], [[CSRPrecondition_]]

INTERFACE ApplyPrecondition
  MODULE SUBROUTINE obj_ApplyPrecondition(precond, sol, rhs, isTranspose)
    TYPE(CSRPrecondition_), INTENT(IN) :: precond
    !! preconditioner made by [[SetPrecondition]]
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! solution, at least `precond%nrow` entries.
    !! The routine does not read its old values.
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side, size `precond%nrow`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, solve with the transposed preconditioner, default false
  END SUBROUTINE obj_ApplyPrecondition
END INTERFACE ApplyPrecondition

!----------------------------------------------------------------------------
!                                            DEALLOCATE@PreconditionMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Release the memory of a preconditioner
!
! Deallocates all arrays and sets the other components to their defaults.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetPrecondition_test_2.F90)
!
! See also: [[SetPrecondition]], [[CSRPrecondition_]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE precond_Deallocate(precond)
    TYPE(CSRPrecondition_), INTENT(INOUT) :: precond
    !! preconditioner to release
  END SUBROUTINE precond_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_PreconditionMethods

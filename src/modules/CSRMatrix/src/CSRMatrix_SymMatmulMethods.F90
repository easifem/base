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

MODULE CSRMatrix_SymMatmulMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SymMatSquare

!----------------------------------------------------------------------------
!                                                             Matmul@MatVec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: Computes the square `A * A` of a square CSR matrix
!
! Computes `A * A` and stores it in `obj`.
! The routine builds the sparsity pattern of the product first.
! Then it fills the values.
! Each row of `obj` has its column indices in increasing order.
! `obj` takes the `matrixProp` of `A`.
! `obj` gets default degree of freedom data with one node per row.
!
! The caller does not need to initiate `obj`.
! The routine deallocates `obj` and initiates it again.
! The result is right for any square `A`, symmetric or not.
!
! @note
! `obj` and `A` must be different objects.
! @endnote
!
! @warning
! `A` must be square.
! In a Debug build a non-square `A` prints an error message,
! and `obj` stays unchanged.
! @endwarning
!
! Changes:
!
! - 2026-12-06: The routine now computes `A * A`. Before, it stopped
!   the program.
!
! Formula:
!
! $$ (A A)_{ij} = \sum_{k} A_{ik} A_{kj} $$
!
! Examples
!
!```fortran
! PROGRAM main
! USE BaseType, ONLY: CSRMatrix_
! USE CSRMatrix_Method, ONLY: Convert
! USE CSRMatrix_Method, ONLY: DEALLOCATE
! USE CSRMatrix_Method, ONLY: GetNNZ
! USE CSRMatrix_Method, ONLY: Initiate
! USE CSRMatrix_Method, ONLY: SymMatSquare
! USE GlobalData, ONLY: DFP
! USE Test_Method, ONLY: OK
! IMPLICIT NONE
!
! REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! TYPE(CSRMatrix_) :: A, obj
!
! CALL Initiate(obj=A, &
!               A=[2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 1.0_DFP, &
!                  1.0_DFP, 4.0_DFP], &
!               IA=[1, 3, 6, 8], JA=[1, 2, 1, 2, 3, 2, 3], &
!               matrixProp="SYM")
!
! CALL SymMatSquare(obj=obj, A=A)
!
! ! Test 1: pattern of A * A
! BLOCK
!   CALL OK(GetNNZ(obj) .EQ. 9, "nnz of A * A")
! END BLOCK
!
! ! Test 2: values of A * A
! BLOCK
!   REAL(DFP), ALLOCATABLE :: dense(:, :)
!   REAL(DFP) :: expected(3, 3)
!   expected = RESHAPE([5.0_DFP, 5.0_DFP, 1.0_DFP, &
!                       5.0_DFP, 11.0_DFP, 7.0_DFP, &
!                       1.0_DFP, 7.0_DFP, 17.0_DFP], [3, 3])
!   CALL Convert(To=dense, From=obj)
!   CALL OK(ALL(SHAPE(dense) .EQ. [3, 3]), "shape of A * A")
!   CALL OK(MAXVAL(ABS(dense - expected)) .LT. tol, "values of A * A")
! END BLOCK
!
! ! Test 3: A is not changed
! BLOCK
!   CALL OK(GetNNZ(A) .EQ. 7, "nnz of A is not changed")
! END BLOCK
!
! CALL DEALLOCATE(obj)
! CALL DEALLOCATE(A)
!
! END PROGRAM main
!```
!
! - [test 1](|base|CSRMatrix/examples/SymMatSquare_test_1.F90)
!
! See also: [[Initiate]], [[Convert]]

INTERFACE SymMatSquare
  MODULE SUBROUTINE obj_SymMatSquare(obj, A)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix that receives `A * A`; it is initiated again
    TYPE(CSRMatrix_), INTENT(IN) :: A
    !! square matrix to square, usually symmetric
  END SUBROUTINE obj_SymMatSquare
END INTERFACE SymMatSquare

END MODULE CSRMatrix_SymMatmulMethods

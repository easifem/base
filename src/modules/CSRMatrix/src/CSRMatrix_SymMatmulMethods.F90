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
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: SymMatSquare

!----------------------------------------------------------------------------
!                                                             Matmul@MatVec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-27
! summary: Computes the square of a symmetric CSR matrix (not implemented)
!
! The aim of this routine is to store the product `A * A` in `obj`,
! where `A` is a symmetric matrix in CSR format.
!
! @warning
! The routine is not implemented yet. It prints a message and stops the
! program.
! @endwarning

INTERFACE SymMatSquare
  MODULE SUBROUTINE obj_SymMatSquare(obj, A)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix that should receive the square of `A`
    TYPE(CSRMatrix_), INTENT(IN) :: A
    !! symmetric matrix to square
  END SUBROUTINE obj_SymMatSquare
END INTERFACE SymMatSquare

END MODULE CSRMatrix_SymMatmulMethods

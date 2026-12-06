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

MODULE CSRMatrix_DBCMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: I4B, LGT, DFP
IMPLICIT NONE
PRIVATE
PUBLIC :: ApplyDBC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Applies Dirichlet boundary conditions to a square CSR matrix
!
! Zeros the rows and the columns of the Dirichlet degrees of freedom.
! Then it sets their diagonal entries to one.
!
! The sparsity pattern does not change. The method does not touch a
! right-hand side vector.
!
! @note
! Every row in `dbcptrs` must store its diagonal entry in the pattern.
! If a row does not, the method sets the row to zero but cannot put one
! on its diagonal, so the matrix is singular. In a Debug build the
! method prints an error message for such a row.
! @endnote
!
! @note
! If the diagonal positions are not yet stored, the method finds and
! stores them in `obj%csr`.
! @endnote
!
! @note
! The matrix should be square. For a rectangular matrix the method
! zeros the rows and the columns with the numbers in `dbcptrs`, and
! sets entry `(i, i)` to one where the pattern stores it. In a Debug
! build the method prints an error message for a rectangular matrix.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/ApplyDBC_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/ApplyDBC_test_2.F90)
!   a row without a diagonal entry
! - [test 3](|base|CSRMatrix/examples/ApplyDBC_test_3.F90)
!   a matrix with more columns than rows

INTERFACE ApplyDBC
  MODULE SUBROUTINE csrMat_ApplyDBC(obj, dbcptrs)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! square matrix, changed in place
    INTEGER(I4B), INTENT(IN) :: dbcptrs(:)
    !! row numbers of the Dirichlet degrees of freedom, in 1..SIZE(obj, 1)
  END SUBROUTINE csrMat_ApplyDBC
END INTERFACE ApplyDBC

END MODULE CSRMatrix_DBCMethods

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

MODULE CSRMatrix_MatVecMethods
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: MatVec
PUBLIC :: AMatVec
PUBLIC :: AtMatvec
PUBLIC :: CSRMatrixAMUX
PUBLIC :: CSRMatrixAMUX_Add
PUBLIC :: CSRMatrixATMUX
PUBLIC :: CSRMatrixATMUX_Add

!----------------------------------------------------------------------------
!                                                           CSRMatrixAMUX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary:  Computes `y = A * x` for a matrix in raw CSR arrays
!
! Multiplies the CSR matrix given by `a`, `ja` and `ia` with `x`.
! The result overwrites the first `n` entries of `y`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixAMUX_test_1.F90)
!
! See also: [[CSRMatrixAMUX_Add]], [[CSRMatrixATMUX]]

INTERFACE CSRMatrixAMUX
  MODULE SUBROUTINE CSRMatrixAMUX1(n, x, y, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, its size is the number of columns
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, `y(1:n)` is overwritten
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero values of the matrix in CSR format
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each entry of `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, size `n + 1`
  END SUBROUTINE CSRMatrixAMUX1
END INTERFACE CSRMatrixAMUX

!----------------------------------------------------------------------------
!                                                             CSRMatrixAMUX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary:  Computes `y = s * A * x` for a matrix in raw CSR arrays
!
! Multiplies the CSR matrix given by `a`, `ja` and `ia` with `x`
! and scales the product by `s`.
! The result overwrites the first `n` entries of `y`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixAMUX_test_1.F90)
!
! See also: [[CSRMatrixAMUX_Add]], [[CSRMatrixATMUX]]

INTERFACE CSRMatrixAMUX
  MODULE SUBROUTINE CSRMatrixAMUX2(n, x, y, a, ja, ia, s)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, its size is the number of columns
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, `y(1:n)` is overwritten
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero values of the matrix in CSR format
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each entry of `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, size `n + 1`
    REAL(DFP), INTENT(IN) :: s
    !! scale factor
  END SUBROUTINE CSRMatrixAMUX2
END INTERFACE CSRMatrixAMUX

!----------------------------------------------------------------------------
!                                                       CSRMatrixAMUX_Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary:  Computes `y = y + s * A * x` for a matrix in raw CSR arrays
!
! Adds `s * A * x` to the first `n` entries of `y`.
! The CSR matrix is given by `a`, `ja` and `ia`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixAMUX_Add_test_1.F90)
!
! See also: [[CSRMatrixAMUX]], [[CSRMatrixATMUX_Add]]

INTERFACE CSRMatrixAMUX_Add
  MODULE SUBROUTINE CSRMatrixAMUX_Add_1(n, x, y, a, ja, ia, s)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, its size is the number of columns
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, `s * A * x` is added to `y(1:n)`
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero values of the matrix in CSR format
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each entry of `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, size `n + 1`
    REAL(DFP), INTENT(IN) :: s
    !! scale factor
  END SUBROUTINE CSRMatrixAMUX_Add_1
END INTERFACE CSRMatrixAMUX_Add

!----------------------------------------------------------------------------
!                                                           CSRMatrixATMUX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary:  Computes `y = A^T * x` for a matrix in raw CSR arrays
!
! Multiplies the transpose of the CSR matrix with `x`.
! The CSR matrix is given by `a`, `ja` and `ia`.
! The routine sets all of `y` to zero first, then stores the result.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixATMUX_test_1.F90)
!
! See also: [[CSRMatrixATMUX_Add]], [[CSRMatrixAMUX]]

INTERFACE CSRMatrixATMUX
  MODULE SUBROUTINE CSRMatrixATMUX1(n, x, y, a, ja, ia)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, `x(1:n)` is used
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the number of columns
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero values of the matrix in CSR format
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each entry of `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, size `n + 1`
  END SUBROUTINE CSRMatrixATMUX1
END INTERFACE CSRMatrixATMUX

!----------------------------------------------------------------------------
!                                                             CSRMatrixATMUX
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary:  Computes `y = s * A^T * x` for a matrix in raw CSR arrays
!
! Multiplies the transpose of the CSR matrix with `x`
! and scales the product by `s`.
! The CSR matrix is given by `a`, `ja` and `ia`.
! The routine sets all of `y` to zero first, then stores the result.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixATMUX_test_1.F90)
!
! See also: [[CSRMatrixATMUX_Add]], [[CSRMatrixAMUX]]

INTERFACE CSRMatrixATMUX
  MODULE SUBROUTINE CSRMatrixATMUX2(n, x, y, a, ja, ia, s)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, `x(1:n)` is used
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the number of columns
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero values of the matrix in CSR format
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each entry of `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, size `n + 1`
    REAL(DFP), INTENT(IN) :: s
    !! scale factor
  END SUBROUTINE CSRMatrixATMUX2
END INTERFACE CSRMatrixATMUX

!----------------------------------------------------------------------------
!                                                       CSRMatrixATMUX_Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary:  Computes `y = y + s * A^T * x` for a matrix in raw CSR arrays
!
! Adds `s * A^T * x` to `y`.
! The CSR matrix is given by `a`, `ja` and `ia`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixATMUX_Add_test_1.F90)
!
! See also: [[CSRMatrixATMUX]], [[CSRMatrixAMUX_Add]]

INTERFACE CSRMatrixATMUX_Add
  MODULE SUBROUTINE CSRMatrixATMUX_Add_1(n, x, y, a, ja, ia, s)
    INTEGER(I4B), INTENT(IN) :: n
    !! number of rows of the matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, `x(1:n)` is used
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the number of columns
    REAL(DFP), INTENT(IN) :: a(:)
    !! nonzero values of the matrix in CSR format
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each entry of `a`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row in `a` and `ja`, size `n + 1`
    REAL(DFP), INTENT(IN) :: s
    !! scale factor
  END SUBROUTINE CSRMatrixATMUX_Add_1
END INTERFACE CSRMatrixATMUX_Add

!----------------------------------------------------------------------------
!                                                    AMatVec1@MatvecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Computes `y = scale * A * x` for a `CSRMatrix_`
!
! Multiplies the matrix `obj` with `x` and scales the product by `scale`.
! The result overwrites `y`.
!
! If `addContribution` is true, it adds the product to `y` instead.
!
! @note
! The number of rows comes from `obj`, not from `SIZE(y)`. `y` needs at
! least `nrow` entries and `x` at least `ncol` entries. Entries of `y`
! after `nrow` do not change. In a Debug build a shorter `x` or `y`
! gives an error message and leaves `y` unchanged.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/AMatVec_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/AMatVec_test_2.F90)
!   `y` longer than the number of rows
!
! See also: [[AtMatvec]], [[MatVec]]

INTERFACE AMatVec
  MODULE SUBROUTINE csrMat_AMatVec1(obj, x, y, addContribution, scale)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the CSR matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, its size is the number of columns
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the number of rows
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, the product is added to `y`; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor; default 1.0
  END SUBROUTINE csrMat_AMatVec1
END INTERFACE AMatVec

!----------------------------------------------------------------------------
!                                                    AMatVec2@MatvecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Computes `y = scale * A * x` for a matrix in MSR format
!
! Multiplies a square matrix stored in MSR format with `x`
! and scales the product by `scale`.
! The result overwrites `y`.
!
! If `addContribution` is true, it adds the product to `y` instead.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/AMatVec_test_1.F90)
!
! See also: [[AtMatvec]], [[MatVec]]

INTERFACE AMatVec
  MODULE SUBROUTINE csrMat_AMatVec2(A, JA, x, y, addContribution, scale)
    REAL(DFP), INTENT(IN) :: A(:)
    !! values of the matrix in MSR format
    INTEGER(I4B), INTENT(IN) :: JA(:)
    !! index array of the MSR format
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the order of the matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, the product is added to `y`; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor; default 1.0
  END SUBROUTINE csrMat_AMatVec2
END INTERFACE AMatvec

!----------------------------------------------------------------------------
!                                                     AtMatvec@MatvecMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-20
! summary: Computes `y = scale * A^T * x` for a `CSRMatrix_`
!
! Multiplies the transpose of `obj` with `x` and scales the product
! by `scale`.
! The result overwrites `y`.
!
! If `addContribution` is true, it adds the product to `y` instead.
!
! @note
! `SIZE(x)` must equal the number of rows and `SIZE(y)` the number of
! columns of `obj`. A debug build checks this in every case. On a
! mismatch it writes an error and returns.
! @endnote
!
! Changes:
!   - 2026-12-08: the size check runs in every case, in debug builds
!     only. Before, it ran only with `addContribution` and a
!     rectangular matrix, also in release builds, easifem/base#1019
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/AtMatvec_test_1.F90)
!
! See also: [[AMatVec]], [[MatVec]]

INTERFACE AtMatvec
  MODULE SUBROUTINE csrMat_AtMatvec(obj, x, y, addContribution, scale)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the CSR matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector, its size is the number of rows of `obj`
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the number of columns of `obj`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, the product is added to `y`; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor; default 1.0
  END SUBROUTINE csrMat_AtMatvec
END INTERFACE AtMatvec

!----------------------------------------------------------------------------
!                                                             Matvec@MatVec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Computes `y = scale * A * x` or `y = scale * A^T * x`
!
! Multiplies the matrix `obj` with `x` and scales the product by `scale`.
! If `isTranspose` is true, it uses the transpose of `obj`.
! The result overwrites `y`.
!
! If `addContribution` is true, it adds the product to `y` instead.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/MatVec_test_1.F90)
!
! See also: [[AMatVec]], [[AtMatvec]]

INTERFACE MatVec
  MODULE SUBROUTINE csrMat_MatVec1(obj, x, y, isTranspose, addContribution, &
                                   scale)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the CSR matrix
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, the transpose of `obj` is used; default `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, the product is added to `y`; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor; default 1.0
  END SUBROUTINE csrMat_MatVec1
END INTERFACE MatVec

!----------------------------------------------------------------------------
!                                                             Matvec@MatVec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Computes `y = scale * A * x` for a matrix in MSR format
!
! Multiplies a square matrix stored in MSR format with `x` and scales
! the product by `scale`.
! The result overwrites `y`.
!
! If `addContribution` is true, it adds the product to `y` instead.
!
! This routine is a thin wrapper of [[AMatVec]].
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/MatVec_test_1.F90)
!
! See also: [[AMatVec]], [[AtMatvec]]

INTERFACE MatVec
  MODULE SUBROUTINE csrMat_MatVec2(A, JA, x, y, addContribution, &
                                   scale)
    REAL(DFP), INTENT(IN) :: A(:)
    !! values of the matrix in MSR format
    INTEGER(I4B), INTENT(IN) :: JA(:)
    !! index array of the MSR format
    REAL(DFP), INTENT(IN) :: x(:)
    !! input vector
    REAL(DFP), INTENT(INOUT) :: y(:)
    !! result vector, its size is the order of the matrix
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, the product is added to `y`; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor; default 1.0
  END SUBROUTINE csrMat_MatVec2
END INTERFACE MatVec

!----------------------------------------------------------------------------
!                                                             Matvec@MatVec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Computes `y = scale * A * x` or `y = scale * A^T * x` with
! `RealVector_` vectors
!
! Multiplies the matrix `obj` with `x` and scales the product by `scale`.
! If `isTranspose` is true, it uses the transpose of `obj`.
! The result overwrites `y`.
!
! If `addContribution` is true, it adds the product to `y` instead.
!
! @note
! The routine takes the lengths of `x` and `y` from the shape of `obj`.
! For `y = A x`, it uses the first `ncol` entries of `x` and the first
! `nrow` entries of `y`. For `y = A^T x`, it uses the first `nrow`
! entries of `x` and the first `ncol` entries of `y`. The vectors must
! hold at least these many entries. A Debug build checks this.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/MatVec_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/MatVec_test_2.F90)
!   rectangular matrix
!
! See also: [[MatVec]], [[AMatVec]], [[AtMatvec]]

INTERFACE MatVec
  MODULE SUBROUTINE csrMat_MatVec3(obj, x, y, isTranspose, addContribution, &
                                   scale)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the CSR matrix
    TYPE(RealVector_), INTENT(IN) :: x
    !! input vector
    TYPE(RealVector_), INTENT(INOUT) :: y
    !! result vector
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isTranspose
    !! if true, the transpose of `obj` is used; default `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, the product is added to `y`; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor; default 1.0
  END SUBROUTINE csrMat_MatVec3
END INTERFACE MatVec

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_MatVecMethods

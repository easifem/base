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
! You should have received a Copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: This module contains methods for RealMatrix_ data type

MODULE RealMatrix_Method
USE GlobalData, ONLY: DFP, I4B, LGT
USE BaseType, ONLY: RealMatrix_
USE BaseType, ONLY: RealMatrixPointer_
USE BaseType, ONLY: RealVector_
IMPLICIT NONE

PRIVATE
PUBLIC :: Shape
PUBLIC :: Size
PUBLIC :: totalDimension
PUBLIC :: SettotalDimension
PUBLIC :: ALLOCATE
PUBLIC :: DEALLOCATE
PUBLIC :: Initiate
PUBLIC :: RealMatrix
PUBLIC :: Eye
PUBLIC :: Convert
PUBLIC :: RealMatrix_Pointer
PUBLIC :: SYM
PUBLIC :: SkewSym
PUBLIC :: MakeDiagonalCopies
PUBLIC :: MakeDiagonalCopies_
PUBLIC :: RANDOM_NUMBER
PUBLIC :: TestMatrix
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: GetPointer
PUBLIC :: Copy
PUBLIC :: Get
PUBLIC :: Get_
PUBLIC :: GetColumn_
PUBLIC :: Display
PUBLIC :: LinearSolver_CG
PUBLIC :: Matmul
PUBLIC :: Set
PUBLIC :: Add

!----------------------------------------------------------------------------
!                                                  Shape@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the shape of a `RealMatrix_` as `[nrow, ncol]`
!
! Returns the number of rows and columns of `obj`.
! If `obj` holds no data, it returns `[0, 0]`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Shape_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Size]]

INTERFACE Shape
  MODULE PURE FUNCTION obj_Shape(obj) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix
    INTEGER(I4B) :: ans(2)
    !! number of rows and columns
  END FUNCTION obj_Shape
END INTERFACE Shape

!----------------------------------------------------------------------------
!                                                  Size@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the number of rows, columns or entries of a `RealMatrix_`
!
! If `dims` is 1, it returns the number of rows.
! If `dims` is 2, it returns the number of columns.
! If `dims` is absent, it returns the number of entries, `nrow * ncol`.
! If `obj` holds no data, it returns 0.
!
! @note
! `dims` must be 1 or 2. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Size_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Shape]]

INTERFACE Size
  MODULE PURE FUNCTION obj_Size(obj, dims) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dims
    !! 1 for rows, 2 for columns; default is the number of entries
    INTEGER(I4B) :: ans
    !! requested size
  END FUNCTION obj_Size
END INTERFACE Size

!----------------------------------------------------------------------------
!                                         totalDimension@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the total dimension (rank) stored in a `RealMatrix_`
!
! Returns the value of the `tDimension` component of `obj`.
! The value is 0 for an object with no data.
! It is 2 once `obj` holds a matrix.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/TotalDimension_test_1.F90)
! - [test 2](|base|RealMatrix/examples/TotalDimension_test_2.F90)
!
! See also: [[RealMatrix_Method:obj_SetTotalDimension]]

INTERFACE TotalDimension
  MODULE PURE FUNCTION obj_TotalDimension(obj) RESULT(ans)
    CLASS(RealMatrix_), INTENT(IN) :: obj
    !! the matrix
    INTEGER(I4B) :: ans
    !! total dimension (rank)
  END FUNCTION obj_TotalDimension
END INTERFACE TotalDimension

!----------------------------------------------------------------------------
!                                               SettotalDimension@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets the total dimension (rank) stored in a `RealMatrix_`
!
! Stores `tDimension` in the `tDimension` component of `obj`.
! It does not change the data of `obj`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/TotalDimension_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_TotalDimension]]

INTERFACE SetTotalDimension
  MODULE PURE SUBROUTINE obj_SetTotalDimension(obj, tDimension)
    CLASS(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix
    INTEGER(I4B), INTENT(IN) :: tDimension
    !! new total dimension
  END SUBROUTINE obj_SetTotalDimension
END INTERFACE SetTotalDimension

!----------------------------------------------------------------------------
!                                                Allocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Allocates memory for a `RealMatrix_` with a given shape
!
! Allocates `obj` with `dims(1)` rows and `dims(2)` columns.
! All entries are zero.
! It then sets the total dimension of `obj` to 2.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Allocate_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Deallocate]]

INTERFACE ALLOCATE
  MODULE PURE SUBROUTINE obj_Allocate(obj, dims)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix to allocate
    INTEGER(I4B), INTENT(IN) :: dims(2)
    !! number of rows and columns
  END SUBROUTINE obj_Allocate
END INTERFACE ALLOCATE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Deallocates the data of a `RealMatrix_`
!
! Frees the data stored in `obj`.
! It then sets the total dimension of `obj` to 0.
! It is safe to call this routine on an object with no data.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Deallocate_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Allocate]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Initiates a `RealMatrix_` from its shape
!
! Allocates `obj` with `Dims(1)` rows and `Dims(2)` columns.
! All entries are zero.
! For example, `CALL Initiate(obj, [2, 3])` creates a 2 by 3 matrix.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Initiate_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Initiate2]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate1(obj, Dims)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix to initiate
    INTEGER(I4B), INTENT(IN) :: Dims(2)
    !! number of rows and columns
  END SUBROUTINE obj_Initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Initiates a `RealMatrix_` from its number of rows and columns
!
! Allocates `obj` with `nrow` rows and `ncol` columns.
! All entries are zero.
! For example, `CALL Initiate(obj, 2, 3)` creates a 2 by 3 matrix.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Initiate_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Initiate1]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate2(obj, nrow, ncol)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix to initiate
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns
  END SUBROUTINE obj_Initiate2
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Initiates a vector of `RealMatrix_`, all with the same shape
!
! Allocates every matrix `obj(j)` with `dims(1)` rows and `dims(2)`
! columns.
! All entries are zero.
!
! Examples
!
! - [test 2](|base|RealMatrix/examples/Initiate_test_2.F90)
!
! See also: [[RealMatrix_Method:obj_Initiate4]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate3(obj, dims)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj(:)
    !! the matrices to initiate
    INTEGER(I4B), INTENT(IN) :: dims(2)
    !! number of rows and columns, used for every matrix
  END SUBROUTINE obj_Initiate3
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Initiates a vector of `RealMatrix_`, each with its own shape
!
! Allocates `obj(j)` with `dims(j, 1)` rows and `dims(j, 2)` columns.
! The first column of `dims` holds the number of rows.
! The second column holds the number of columns.
! All entries are zero.
!
! @note
! `SIZE(dims, 1)` must be at least `SIZE(obj)`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 2](|base|RealMatrix/examples/Initiate_test_2.F90)
!
! See also: [[RealMatrix_Method:obj_Initiate3]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate4(obj, dims)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj(:)
    !! the matrices to initiate
    INTEGER(I4B), INTENT(IN) :: dims(:, :)
    !! shapes, one row `[nrow, ncol]` per matrix
  END SUBROUTINE obj_Initiate4
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-03-19
! summary: Initiates a `RealMatrix_` from a 2D array
!
! Copies `val` into `obj%val`.
! The matrix gets the shape of `val`.
! It then sets the total dimension of `obj` to 2.
!
! This routine is also the assignment `obj = val`.
!
! Examples
!
! - [test 3](|base|RealMatrix/examples/Initiate_test_3.F90)
!
! See also: [[RealMatrix_Method:obj_Initiate1]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate5(obj, val)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix to initiate
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! the values to copy
  END SUBROUTINE obj_Initiate5
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Initiate5
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Matrix@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns a `RealMatrix_` from its shape
!
! Returns a matrix with `dims(1)` rows and `dims(2)` columns.
! All entries are zero.
! For example, `obj = RealMatrix([2, 3])` creates a 2 by 3 matrix.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/RealMatrix_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Initiate1]]

INTERFACE RealMatrix
  MODULE PURE FUNCTION Constructor1(dims) RESULT(obj)
    TYPE(RealMatrix_) :: obj
    !! the new matrix
    INTEGER(I4B), INTENT(IN) :: dims(2)
    !! number of rows and columns
  END FUNCTION Constructor1
END INTERFACE RealMatrix

!----------------------------------------------------------------------------
!                                                    Eye@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-04
! summary: Returns the identity matrix as a `RealMatrix_`
!
! Returns the `m` by `m` identity matrix.
! The diagonal entries are 1 and all other entries are 0.
! The argument `dataType` only selects this specific function.
! Its value is not used.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Eye_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_Eye1(m, dataType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: m
    !! number of rows and columns
    TYPE(RealMatrix_), INTENT(IN) :: dataType
    !! a `RealMatrix_`, only used to select this function
    TYPE(RealMatrix_) :: ans
    !! the identity matrix
  END FUNCTION obj_Eye1
END INTERFACE

INTERFACE Eye
  MODULE PROCEDURE obj_Eye1
END INTERFACE Eye

!----------------------------------------------------------------------------
!                                                 Convert@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Changes the storage order of the degrees of freedom in a matrix
!
! Copies `from` into `to` with the rows and columns reordered.
! The matrix `from` is not changed.
! The reordering switches between two storage formats.
! Element matrices are usually stored with the degrees of freedom
! grouped by node or by degree of freedom.
! `Conversion` selects the direction.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Convert_test_1.F90)
!   shows both directions and the round trip

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert1(from, to, Conversion, &
                                      nns, tdof)
    TYPE(RealMatrix_), INTENT(IN) :: from
    !! matrix in the source format
    TYPE(RealMatrix_), INTENT(INOUT) :: to
    !! matrix in the target format
    INTEGER(I4B), INTENT(IN) :: Conversion
    !! `NodesToDOF` or `DOFToNodes`, both defined in `GlobalData`
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes (shape functions) of the element
    INTEGER(I4B), INTENT(IN) :: tdof
    !! total number of degrees of freedom per node
  END SUBROUTINE obj_Convert1
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                         Matrix_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Returns a pointer to a new `RealMatrix_` from its shape
!
! Declares a function that returns a pointer to a `RealMatrix_` with
! `Dims(1)` rows and `Dims(2)` columns.
!
! @warning
! No submodule implements this function. Do not call it.
! @endwarning
!
! See also: [[RealMatrix_Method:Constructor1]]

INTERFACE RealMatrix_Pointer
  MODULE PURE FUNCTION Constructor_1(Dims) RESULT(obj)
    CLASS(RealMatrix_), POINTER :: obj
    !! the new matrix
    INTEGER(I4B), INTENT(IN) :: Dims(2)
    !! number of rows and columns
  END FUNCTION Constructor_1
END INTERFACE RealMatrix_Pointer

!----------------------------------------------------------------------------
!                                                    Sym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the symmetric part of a `RealMatrix_`
!
! Returns a matrix with values `0.5 * (obj%val + TRANSPOSE(obj%val))`.
! The matrix `obj` must be square.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Sym_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Sym2]]

INTERFACE Sym
  MODULE PURE FUNCTION obj_Sym1(obj) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! square matrix
    TYPE(RealMatrix_) :: ans
    !! symmetric part, same shape as `obj`
  END FUNCTION obj_Sym1
END INTERFACE Sym

!----------------------------------------------------------------------------
!                                                    Sym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the symmetric part of a 2D array
!
! Returns `0.5 * (obj + TRANSPOSE(obj))`.
! The array `obj` must be square.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Sym_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Sym1]]

INTERFACE Sym
  MODULE PURE FUNCTION obj_Sym2(obj) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj(:, :)
    !! square array
    REAL(DFP) :: ans(SIZE(obj, 1), SIZE(obj, 2))
    !! symmetric part, same shape as `obj`
  END FUNCTION obj_Sym2
END INTERFACE Sym

!----------------------------------------------------------------------------
!                                                SkewSym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the skew-symmetric part of a `RealMatrix_`
!
! Returns a matrix with values `0.5 * (obj%val - TRANSPOSE(obj%val))`.
! The matrix `obj` must be square.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/SkewSym_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_SkewSym2]]

INTERFACE SkewSym
  MODULE PURE FUNCTION obj_SkewSym1(obj) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! square matrix
    TYPE(RealMatrix_) :: ans
    !! skew-symmetric part, same shape as `obj`
  END FUNCTION obj_SkewSym1
END INTERFACE SkewSym

!----------------------------------------------------------------------------
!                                                 SkewSym@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the skew-symmetric part of a 2D array
!
! Returns `0.5 * (obj - TRANSPOSE(obj))`.
! The array `obj` must be square.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/SkewSym_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_SkewSym1]]

INTERFACE SkewSym
  MODULE PURE FUNCTION obj_SkewSym2(obj) RESULT(ans)
    REAL(DFP), INTENT(IN) :: obj(:, :)
    !! square array
    REAL(DFP) :: ans(SIZE(obj, 1), SIZE(obj, 2))
    !! skew-symmetric part, same shape as `obj`
  END FUNCTION obj_SkewSym2
END INTERFACE SkewSym

!----------------------------------------------------------------------------
!                                      MakeDiagonalCopies@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Replaces a 2D array by a block diagonal array of its copies
!
! Places `ncopy` copies of `mat` along the diagonal of a larger array.
! All other blocks are zero.
! The result replaces the values of `mat`.
! If `mat` has `m` rows and `n` columns, the result has `ncopy * m` rows
! and `ncopy * n` columns.
! If `mat` is not allocated, the routine does nothing.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/MakeDiagonalCopies_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_MakeDiagonalCopies2]]

INTERFACE MakeDiagonalCopies
  MODULE PURE SUBROUTINE obj_MakeDiagonalCopies1(mat, ncopy)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! on input the block to copy, on output the block diagonal array
    INTEGER(I4B), INTENT(IN) :: ncopy
    !! number of copies
  END SUBROUTINE obj_MakeDiagonalCopies1
END INTERFACE MakeDiagonalCopies

!----------------------------------------------------------------------------
!                                     MakeDiagonalCopies_@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies a block along the diagonal of the same 2D array
!
! Copies the block `mat(1:nrow, 1:ncol)` to the next `ncopy - 1` diagonal
! positions of `mat`.
! The routine does not allocate `mat`.
! It leaves the other entries of `mat` as they are.
!
! @note
! `mat` must have at least `ncopy * nrow` rows and `ncopy * ncol` columns.
! @endnote
!
! @note
! The routine does not set the off-diagonal blocks to zero.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/MakeDiagonalCopies__test_1.F90)
!
! See also: [[RealMatrix_Method:obj_MakeDiagonalCopies1]]

INTERFACE MakeDiagonalCopies_
  MODULE PURE SUBROUTINE obj_MakeDiagonalCopies1_(mat, ncopy, nrow, ncol)
    REAL(DFP), INTENT(INOUT) :: mat(:, :)
    !! holds the block in `mat(1:nrow, 1:ncol)`, receives the copies
    INTEGER(I4B), INTENT(IN) :: ncopy
    !! total number of blocks on the diagonal, including the original
    INTEGER(i4b), INTENT(IN) :: nrow, ncol
    !! number of rows and columns of the block to copy
  END SUBROUTINE obj_MakeDiagonalCopies1_
END INTERFACE MakeDiagonalCopies_

!----------------------------------------------------------------------------
!                                      MakeDiagonalCopies@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Builds a block diagonal array from copies of a 2D array
!
! Places `ncopy` copies of `from` along the diagonal of `to`.
! All other blocks of `to` are zero.
! If `from` has `m` rows and `n` columns, `to` gets `ncopy * m` rows
! and `ncopy * n` columns.
! The routine allocates `to` and discards its previous values.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/MakeDiagonalCopies_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_MakeDiagonalCopies1]]

INTERFACE MakeDiagonalCopies
  MODULE PURE SUBROUTINE obj_MakeDiagonalCopies2(from, to, ncopy)
    REAL(DFP), INTENT(IN) :: from(:, :)
    !! the block to copy
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: to(:, :)
    !! the block diagonal array
    INTEGER(I4B), INTENT(IN) :: ncopy
    !! number of copies
  END SUBROUTINE obj_MakeDiagonalCopies2
END INTERFACE MakeDiagonalCopies

!----------------------------------------------------------------------------
!                                      MakeDiagonalCopies@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Writes copies of a 2D array along the diagonal of another array
!
! Writes `ncopy` copies of `from` along the diagonal of `to`.
! The routine does not allocate `to`.
! It changes only the diagonal blocks and leaves the other entries as
! they are.
!
! @note
! `to` must have at least `ncopy * SIZE(from, 1)` rows and
! `ncopy * SIZE(from, 2)` columns.
! @endnote
!
! @note
! The routine does not set the off-diagonal blocks to zero.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/MakeDiagonalCopies__test_1.F90)
!
! See also: [[RealMatrix_Method:obj_MakeDiagonalCopies2]]

INTERFACE MakeDiagonalCopies_
  MODULE PURE SUBROUTINE obj_MakeDiagonalCopies2_(from, to, ncopy)
    REAL(DFP), INTENT(IN) :: from(:, :)
    !! the block to copy
    REAL(DFP), INTENT(INOUT) :: to(:, :)
    !! receives the copies along its diagonal
    INTEGER(I4B), INTENT(IN) :: ncopy
    !! number of copies
  END SUBROUTINE obj_MakeDiagonalCopies2_
END INTERFACE MakeDiagonalCopies_

!----------------------------------------------------------------------------
!                                       MakeDiagonalCopies@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Replaces a `RealMatrix_` by a block diagonal matrix of its copies
!
! Places `ncopy` copies of `Mat` along the diagonal of a larger matrix.
! All other blocks are zero.
! The larger matrix replaces the values of `Mat`.
! If `Mat` has `m` rows and `n` columns, the result has `ncopy * m` rows
! and `ncopy * n` columns.
! If `Mat` has no values, the routine does nothing.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/MakeDiagonalCopies_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_MakeDiagonalCopies1]]

INTERFACE MakeDiagonalCopies
  MODULE PURE SUBROUTINE obj_MakeDiagonalCopies3(Mat, ncopy)
    TYPE(RealMatrix_), INTENT(INOUT) :: Mat
    !! on input the block to copy, on output the block diagonal matrix
    INTEGER(I4B), INTENT(IN) :: ncopy
    !! number of copies
  END SUBROUTINE obj_MakeDiagonalCopies3
END INTERFACE MakeDiagonalCopies

!----------------------------------------------------------------------------
!                                                          MakeDiagonalCopies
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                      MakeDiagonalCopies@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Builds a block diagonal `RealMatrix_` from copies of another
!
! Places `ncopy` copies of `from` along the diagonal of `to`.
! All other blocks of `to` are zero.
! If `from` has `m` rows and `n` columns, `to` gets `ncopy * m` rows
! and `ncopy * n` columns.
! The routine discards the previous values of `to`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/MakeDiagonalCopies_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_MakeDiagonalCopies2]]

INTERFACE MakeDiagonalCopies
  MODULE PURE SUBROUTINE obj_MakeDiagonalCopies4(from, to, ncopy)
    TYPE(RealMatrix_), INTENT(IN) :: from
    !! the block to copy
    TYPE(RealMatrix_), INTENT(INOUT) :: to
    !! the block diagonal matrix
    INTEGER(I4B), INTENT(IN) :: ncopy
    !! number of copies
  END SUBROUTINE obj_MakeDiagonalCopies4
END INTERFACE MakeDiagonalCopies

!----------------------------------------------------------------------------
!                                          Random_number@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Fills a `RealMatrix_` with random numbers
!
! Fills `obj` with random numbers from the Fortran `RANDOM_NUMBER`
! intrinsic. Each value lies in the range 0 to 1, with 1 excluded.
!
! The shape of the result depends on `m` and `n`.
!
! 1. If both are present, `obj` becomes an `m` by `n` matrix.
! 2. If only `m` is present, `obj` becomes an `m` by `m` matrix.
! 3. If only `n` is present, `obj` becomes an `n` by `n` matrix.
! 4. If neither is present, the routine keeps the current shape.
!
! @note
! In case 4, `obj` must already hold values.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Random_Number_test_1.F90)

INTERFACE Random_Number
  MODULE SUBROUTINE obj_Random_Number1(obj, m, n)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! the matrix to fill
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: m, n
    !! number of rows `m` and columns `n`; see the description
  END SUBROUTINE obj_Random_Number1
END INTERFACE Random_Number

!----------------------------------------------------------------------------
!                                             TestMatrix@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns a sample matrix for tests
!
! Returns the sample matrix number `matNo`.
! Only matrix 1 exists. It is a 4 by 4 matrix.
!
! @note
! For any other `matNo`, the result `Ans` is not allocated.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/TestMatrix_test_1.F90)

INTERFACE
  MODULE FUNCTION TestMatrix(matNo) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: matNo
    !! number of the sample matrix; only 1 exists
    REAL(DFP), ALLOCATABLE :: Ans(:, :)
    !! the sample matrix
  END FUNCTION TestMatrix
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the values of a `RealMatrix_` as a 2D array
!
! Returns a copy of the values of `obj` as a 2D array.
! If `obj` has no values, the result has shape `[0, 0]`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Get1b]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get1(obj, dataType) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    REAL(DFP), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! copy of the values of `obj`
  END FUNCTION obj_Get1
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                            Get_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies the values of a `RealMatrix_` into an existing 2D array
!
! Copies the values of `obj` into the top-left block of `ans`.
! The routine does not allocate `ans`.
! It returns the size of the copied block in `nrow` and `ncol`.
! If `obj` has no values, it sets `nrow` and `ncol` to 0 and leaves `ans`
! unchanged.
!
! @note
! `ans` must have at least as many rows and columns as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get__test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Get1]]

INTERFACE Get_
  MODULE PURE SUBROUTINE obj_Get_1(obj, ans, nrow, ncol)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! receives the values in `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns copied
  END SUBROUTINE obj_Get_1
END INTERFACE Get_

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns the values of a `RealMatrix_` as a 2D array
!
! Returns a copy of the values of `obj` as a 2D array.
! This form needs no `dataType` argument.
! It gives the same result as `Get(obj, 1.0_DFP)`.
! If `obj` has no values, the result has shape `[0, 0]`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Get1]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get1b(obj) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! copy of the values of `obj`
  END FUNCTION obj_Get1b
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns selected rows and columns of a `RealMatrix_` as a 2D array
!
! Returns the block of `obj` given by the row list `rindx` and the
! column list `cindx`.
! The result has shape `[SIZE(rindx), SIZE(cindx)]`.
! Entry `(i, j)` of the result is entry `(rindx(i), cindx(j))` of `obj`.
!
! @note
! `obj` must hold values, and every index must lie inside its shape.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Get_2]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get2(obj, rindx, cindx, dataType) &
    RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    INTEGER(I4B), INTENT(IN) :: rindx(:), cindx(:)
    !! row indices and column indices to extract
    REAL(DFP), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! the selected values, shape `[SIZE(rindx), SIZE(cindx)]`
  END FUNCTION obj_Get2
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                            Get_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies selected rows and columns of a `RealMatrix_` into an array
!
! Copies the block of `obj` given by `rindx` and `cindx` into the
! top-left corner of `ans`.
! The routine does not allocate `ans`.
! It returns the size of the copied block in `nrow` and `ncol`.
! If `obj` has no values, it sets `nrow` and `ncol` to 0 and leaves `ans`
! unchanged.
!
! @note
! `ans` must have at least `SIZE(rindx)` rows and `SIZE(cindx)` columns.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get__test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Get2]]

INTERFACE Get_
  MODULE PURE SUBROUTINE obj_Get_2(obj, rindx, cindx, ans, nrow, ncol)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    INTEGER(I4B), INTENT(IN) :: rindx(:), cindx(:)
    !! row indices and column indices to extract
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! receives the values in `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns copied, `SIZE(rindx)` and `SIZE(cindx)`
  END SUBROUTINE obj_Get_2
END INTERFACE Get_

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns a strided square section of a `RealMatrix_` as a 2D array
!
! Returns the section `iStart:iEnd:Stride` of both the rows and the
! columns of `obj`.
! This equals the Fortran expression
! `obj%val(iStart:iEnd:Stride, iStart:iEnd:Stride)`.
!
! @note
! `obj` must hold values, and the section must lie inside its shape.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Get_3]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get3(obj, iStart, iEnd, Stride, &
                                dataType) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    INTEGER(I4B), INTENT(IN) :: iStart, iEnd, Stride
    !! first index, last index and step of the section
    REAL(DFP), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! the selected values
  END FUNCTION obj_Get3
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                            Get_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies a strided square section of a `RealMatrix_` into an array
!
! Copies the section `iStart:iEnd:stride` of both the rows and the
! columns of `obj` into the top-left corner of `ans`.
! The routine does not allocate `ans`.
! It returns the size of the copied block in `nrow` and `ncol`.
! The block is square, so `nrow` equals `ncol`.
! Both equal `(iEnd - iStart) / stride + 1`, or 0 if the section is
! empty.
! If `obj` has no values, it sets `nrow` and `ncol` to 0 and leaves `ans`
! unchanged.
!
! @note
! `ans` must be large enough for the section.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get__test_2.F90)
!
! See also: [[RealMatrix_Method:obj_Get3]]

INTERFACE Get_
  MODULE PURE SUBROUTINE obj_Get_3(obj, iStart, iEnd, stride, ans, nrow, &
                                   ncol)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    INTEGER(I4B), INTENT(IN) :: iStart, iEnd, stride
    !! first index, last index and step of the section
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! receives the values in `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns copied
  END SUBROUTINE obj_Get_3
END INTERFACE Get_

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Returns a copy of a `RealMatrix_` as a new `RealMatrix_`
!
! Returns a new `RealMatrix_` that holds a copy of the values of `obj`.
! The total dimension of the result is 2.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_2.F90)
!
! See also: [[RealMatrix_Method:obj_Copy2]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get4(obj, dataType) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to copy
    TYPE(RealMatrix_), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    TYPE(RealMatrix_) :: ans
    !! copy of `obj`
  END FUNCTION obj_Get4
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns selected rows and columns of a `RealMatrix_` as a new one
!
! Returns a new `RealMatrix_` that holds the block of `obj` given by the
! row list `rindx` and the column list `cindx`.
! The result has shape `[SIZE(rindx), SIZE(cindx)]` and total dimension 2.
!
! @note
! Every index must lie inside the shape of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_2.F90)
!
! See also: [[RealMatrix_Method:obj_Get2]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get5(obj, rindx, cindx, dataType) &
    RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    INTEGER(I4B), INTENT(IN) :: rindx(:), cindx(:)
    !! row indices and column indices to extract
    TYPE(RealMatrix_), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    TYPE(RealMatrix_) :: ans
    !! the selected values
  END FUNCTION obj_Get5
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns a strided square section of a `RealMatrix_` as a new one
!
! Returns a new `RealMatrix_` that holds the section `iStart:iEnd:stride`
! of both the rows and the columns of `obj`.
! The total dimension of the result is 2.
!
! @note
! The section must lie inside the shape of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_2.F90)
!
! See also: [[RealMatrix_Method:obj_Get3]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get6(obj, iStart, iEnd, &
                                stride, dataType) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! the matrix to read
    INTEGER(I4B), INTENT(IN) :: iStart, iEnd, stride
    !! first index, last index and step of the section
    TYPE(RealMatrix_), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    TYPE(RealMatrix_) :: ans
    !! the selected values
  END FUNCTION obj_Get6
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                             Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Joins a 2D array of `RealMatrix_` blocks into one 2D array
!
! Treats `obj` as a block matrix and joins its blocks into one 2D array.
! Block `obj(i, j)` fills the position of block row `i` and block
! column `j`.
! Blocks in the same block row must have the same number of rows.
! Blocks in the same block column must have the same number of columns.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_3.F90)
! - [test 2](|base|RealMatrix/examples/Get_test_4.F90)
!   with blocks of different widths
!
! See also: [[RealMatrix_Method:obj_Get8]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get7(obj, dataType) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj(:, :)
    !! the blocks, each a `RealMatrix_` that holds values
    REAL(DFP), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! the joined values
  END FUNCTION obj_Get7
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Get@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Joins a 2D array of `RealMatrix_` blocks into one `RealMatrix_`
!
! Treats `obj` as a block matrix and joins its blocks into one
! `RealMatrix_`.
! The block layout rules are the same as for the version of `Get` that
! returns a 2D array.
! The total dimension of the result is 2.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Get_test_3.F90)
!
! See also: [[RealMatrix_Method:obj_Get7]]

INTERFACE Get
  MODULE PURE FUNCTION obj_Get8(obj, dataType) RESULT(ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj(:, :)
    !! the blocks, each a `RealMatrix_` that holds values
    TYPE(RealMatrix_), INTENT(IN) :: dataType
    !! selects this version of `Get`; the routine ignores its value
    TYPE(RealMatrix_) :: ans
    !! the joined values
  END FUNCTION obj_Get8
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                            Copy@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies the values of a `RealMatrix_` into a 2D array
!
! Copies the values of `from` into the allocatable array `to`.
! The assignment allocates `to` with the shape of `from`.
! The same routine is available as `Convert`.
!
! @note
! `from` must hold values.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Copy_test_1.F90)
!
! See also: [[RealMatrix_Method:obj_Copy2]]

INTERFACE Copy
  MODULE PURE SUBROUTINE obj_Copy1(from, to)
    TYPE(RealMatrix_), INTENT(IN) :: from
    !! the matrix to copy
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: to(:, :)
    !! receives the values of `from`
  END SUBROUTINE obj_Copy1
END INTERFACE Copy

INTERFACE Convert
  MODULE PROCEDURE obj_Copy1
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                                             Copy@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies a `RealMatrix_` into another `RealMatrix_`
!
! Copies the values of `from` into `to`.
! It reallocates the values of `to` to the shape of `from`.
! It sets the total dimension of `to` to 2.
!
! The assignment `to = from` calls this routine.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Copy_test_1.F90)
!
! See also: [[obj_Copy3]]

INTERFACE Copy
  MODULE PURE SUBROUTINE obj_Copy2(from, to)
    TYPE(RealMatrix_), INTENT(IN) :: from
    !! source matrix
    TYPE(RealMatrix_), INTENT(INOUT) :: to
    !! destination matrix
  END SUBROUTINE obj_Copy2
END INTERFACE Copy

INTERFACE Convert
  MODULE PROCEDURE obj_Copy2
END INTERFACE Convert

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Copy2
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Copy@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies a 2D array into a `RealMatrix_`
!
! Copies the values of `from` into `to`.
! It reallocates the values of `to` to the shape of `from`.
! It sets the total dimension of `to` to 2.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Copy_test_1.F90)
!
! See also: [[obj_Copy2]]

INTERFACE Copy
  MODULE PURE SUBROUTINE obj_Copy3(from, to)
    REAL(DFP), INTENT(IN) :: from(:, :)
    !! source array
    TYPE(RealMatrix_), INTENT(INOUT) :: to
    !! destination matrix
  END SUBROUTINE obj_Copy3
END INTERFACE Copy

INTERFACE Convert
  MODULE PROCEDURE obj_Copy3
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                                      GetPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Returns a pointer to the values of a `RealMatrix_`
!
! Returns a 2D pointer to the values stored in `obj`. It does not copy data.
!
! @warning
! The pointer is valid only while `obj` exists and is not reallocated.
! @endwarning
!
! Returns:
!   Ans : REAL(DFP) pointer - points to `obj%val`
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/GetPointer_test_1.F90)

INTERFACE GetPointer
  MODULE FUNCTION obj_GetPointer(obj, dataType) RESULT(Ans)
    TYPE(RealMatrix_), INTENT(IN), TARGET :: obj
    !! matrix
    REAL(DFP), INTENT(IN) :: dataType
    !! only selects the real-valued version, its value is not used
    REAL(DFP), POINTER :: Ans(:, :)
    !! pointer to the values of `obj`
  END FUNCTION obj_GetPointer
END INTERFACE GetPointer

!----------------------------------------------------------------------------
!                                                       GetColumn_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Copies one column of a `RealMatrix_` into an existing vector
!
! Copies column `col` of `obj` into `ans` and returns the length in
! `tsize`. This is the non-allocating variant, so `ans` must be large
! enough.
!
! If `obj` holds no values, it leaves `ans` alone and sets `tsize` to 0.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/GetColumn__test_1.F90)

INTERFACE GetColumn_
  MODULE PURE SUBROUTINE obj_GetColumn_1(obj, col, ans, tsize)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! matrix
    INTEGER(I4B), INTENT(IN) :: col
    !! column number, from 1 to the number of columns of `obj`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! receives the column in `ans(1:tsize)`, size at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, the number of rows of `obj`
  END SUBROUTINE obj_GetColumn_1
END INTERFACE GetColumn_

!----------------------------------------------------------------------------
!                                                                Display@IO
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Displays the values of a `RealMatrix_`
!
! Writes the message `msg`, then the matrix values, to a unit.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Display_test_1.F90)
!
! See also: [[obj_Display2]]

INTERFACE Display
  MODULE SUBROUTINE obj_Display1(obj, msg, unitno)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! matrix to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the values
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! output unit, optional
  END SUBROUTINE obj_Display1
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                                Display@IO
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-03-19
! summary: Displays the values of a vector of `RealMatrix_`
!
! Displays each matrix of `obj` in order.
! The message of the `j`-th matrix is `msg` followed by ` (j): `.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Display_test_1.F90)
!
! See also: [[obj_Display1]]

INTERFACE Display
  MODULE SUBROUTINE obj_Display2(obj, msg, unitno)
    TYPE(RealMatrix_), INTENT(IN) :: obj(:)
    !! matrices to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before each matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! output unit, optional
  END SUBROUTINE obj_Display2
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                 CG@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Solves a symmetric positive definite system by conjugate gradient
!
! Solves `mat * sol = rhs` with the conjugate gradient method.
! `sol` holds the initial guess on input and the solution on output.
! This version makes its own work array of size `SIZE(rhs)` x 3.
! Use [[obj_LinearSolver_CG2]] to supply the work array yourself.
!
! The stopping rules are the same as in [[obj_LinearSolver_CG2]].
!
! @note
! `mat` must be symmetric and positive definite.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/LinearSolver_CG_test_1.F90)
! - [test 2](|base|RealMatrix/examples/LinearSolver_CG_test_2.F90)
!   with `relativeToRHS`
! - [test 3](|base|RealMatrix/examples/LinearSolver_CG_test_3.F90)
!   with `restartAfter`
! - [test 4](|base|RealMatrix/examples/LinearSolver_CG_test_4.F90)
!   with `restartAfter` equal to 0 and 1
! - [test 5](|base|RealMatrix/examples/LinearSolver_CG_test_5.F90)
!   with `relativeToRHS` and an exact initial guess
! - [test 6](|base|RealMatrix/examples/LinearSolver_CG_test_6.F90)
!   with `maxIter` equal to 0 and 1
!
! See also: [[obj_LinearSolver_CG2]]

INTERFACE LinearSolver_CG
  MODULE PURE SUBROUTINE obj_LinearSolver_CG1( &
    mat, rhs, sol, maxIter, rtol, atol, convergenceIn, &
    relativeToRHS, restartAfter)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! symmetric positive definite matrix, at least `tsize` x `tsize`,
    !! where `tsize = SIZE(rhs)`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side, size `tsize`
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output, size at least `tsize`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations.
    !! 0 means no iteration, a negative value means no limit.
    !! The default is `MIN(tsize, 10)`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: rtol
    !! relative tolerance, default is `1.0E-6`
    REAL(DFP), OPTIONAL, INTENT(IN) :: atol
    !! absolute tolerance, default is 0.0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceIn
    !! what the error measures.
    !! `convOpt%res` is the residual norm and is the default.
    !! `convOpt%sol` is the size of the last solution update.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: relativetoRHS
    !! if true, the tolerance is relative to the norm of `rhs`.
    !! If false, it is relative to the starting error.
    !! The default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: restartAfter
    !! if positive, the solver recomputes the residual as
    !! `rhs - mat * sol` every `restartAfter` iterations
  END SUBROUTINE obj_LinearSolver_CG1
END INTERFACE LinearSolver_CG

!----------------------------------------------------------------------------
!                                                 CG@IterativeSolverMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Solves a symmetric positive definite system by conjugate gradient
!
! Solves `mat * sol = rhs` with the conjugate gradient method.
! `sol` holds the initial guess on input and the solution on output.
! The caller supplies the work array `w`, so the routine allocates nothing.
!
! The iteration stops when the error is at most `rtol * e0 + atol`.
! Here `e0` is the starting error, or the norm of `rhs` if
! `relativeToRHS` is true.
! It also stops after `maxIter` iterations.
! With `maxIter = 0`, the routine leaves `sol` unchanged.
! The routine returns at once if the initial guess already meets the
! tolerance with `convergenceIn = convOpt%res`.
! This check uses the starting residual norm, also when `relativeToRHS`
! is true.
!
! The routine updates the residual by the usual CG recursion.
! If `restartAfter` is positive, every `restartAfter`-th iteration
! replaces it with the true residual `rhs - mat * sol`.
! This limits the drift from round-off.
! A `restartAfter` of 0 or less is the same as leaving it out.
!
! @note
! `mat` must be symmetric and positive definite.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/LinearSolver_CG_test_1.F90)
! - [test 2](|base|RealMatrix/examples/LinearSolver_CG_test_2.F90)
!   with `relativeToRHS`
! - [test 3](|base|RealMatrix/examples/LinearSolver_CG_test_3.F90)
!   with `restartAfter`
! - [test 4](|base|RealMatrix/examples/LinearSolver_CG_test_4.F90)
!   with `restartAfter` equal to 0 and 1
! - [test 5](|base|RealMatrix/examples/LinearSolver_CG_test_5.F90)
!   with `relativeToRHS` and an exact initial guess
! - [test 6](|base|RealMatrix/examples/LinearSolver_CG_test_6.F90)
!   with `maxIter` equal to 0 and 1
!
! See also: [[obj_LinearSolver_CG1]]

INTERFACE LinearSolver_CG
  MODULE PURE SUBROUTINE obj_LinearSolver_CG2( &
    mat, rhs, sol, w, maxIter, rtol, atol, convergenceIn, &
    relativeToRHS, restartAfter)
    REAL(DFP), INTENT(IN) :: mat(:, :)
    !! symmetric positive definite matrix, at least `tsize` x `tsize`,
    !! where `tsize = SIZE(rhs)`
    REAL(DFP), INTENT(IN) :: rhs(:)
    !! right-hand side, size `tsize`
    REAL(DFP), INTENT(INOUT) :: sol(:)
    !! initial guess on input, solution on output, size at least `tsize`
    REAL(DFP), INTENT(INOUT) :: w(:, :)
    !! work array with at least `tsize` rows and 3 columns
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations.
    !! 0 means no iteration, a negative value means no limit.
    !! The default is `MIN(tsize, 10)`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: rtol
    !! relative tolerance, default is `1.0E-6`
    REAL(DFP), OPTIONAL, INTENT(IN) :: atol
    !! absolute tolerance, default is 0.0
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceIn
    !! what the error measures.
    !! `convOpt%res` is the residual norm and is the default.
    !! `convOpt%sol` is the size of the last solution update.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: relativetoRHS
    !! if true, the tolerance is relative to the norm of `rhs`.
    !! If false, it is relative to the starting error.
    !! The default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: restartAfter
    !! if positive, the solver recomputes the residual as
    !! `rhs - mat * sol` every `restartAfter` iterations
  END SUBROUTINE obj_LinearSolver_CG2
END INTERFACE LinearSolver_CG

!----------------------------------------------------------------------------
!                                                MatMul@MatrixMultiplication
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Multiplies two `RealMatrix_` objects
!
! Returns the matrix product of `obj1` and `obj2` as a new `RealMatrix_`.
! The result has two dimensions, as set by `SetTotalDimension`.
!
! @note
! The number of columns of `obj1` must equal the number of rows of `obj2`.
! @endnote
!
! Returns:
!   Ans : `RealMatrix_` - the matrix `obj1 * obj2`
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Matmul_test_1.F90)
!
! See also: [[obj_MatMul2]]

INTERFACE Matmul
  MODULE PURE FUNCTION obj_MatMul1(obj1, obj2) RESULT(Ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj1, obj2
    !! `obj1` is the left matrix, `obj2` is the right matrix
    TYPE(RealMatrix_) :: Ans
    !! product matrix
  END FUNCTION obj_MatMul1
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                MatMul@MatrixMultiplication
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Multiplies a `RealMatrix_` by a real vector
!
! Returns the product of the matrix `obj` and the vector `Vec`.
! The result is an allocatable vector with one entry per row of `obj`.
!
! @note
! The number of columns of `obj` must equal `SIZE(Vec)`.
! @endnote
!
! Returns:
!   Ans : REAL(DFP) - the vector `obj * Vec`
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Matmul_test_1.F90)
!
! See also: [[obj_MatMul1]]

INTERFACE Matmul
  MODULE PURE FUNCTION obj_MatMul2(obj, Vec) RESULT(Ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! matrix
    REAL(DFP), INTENT(IN) :: Vec(:)
    !! vector, `SIZE(Vec)` equals the number of columns of `obj`
    REAL(DFP), ALLOCATABLE :: Ans(:)
    !! product vector, one entry per row of `obj`
  END FUNCTION obj_MatMul2
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                MatMul@MatrixMultiplication
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Multiplies a `RealMatrix_` by a `RealVector_`
!
! Returns the product of the matrix `obj` and the vector `Vec`.
! The result is a new `RealVector_` with one entry per row of `obj`.
!
! @note
! The number of columns of `obj` must equal the size of `Vec`.
! @endnote
!
! Returns:
!   Ans : `RealVector_` - the vector `obj * Vec`
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Matmul_test_1.F90)
!
! See also: [[obj_MatMul2]]

INTERFACE Matmul
  MODULE PURE FUNCTION obj_MatMul3(obj, Vec) RESULT(Ans)
    TYPE(RealMatrix_), INTENT(IN) :: obj
    !! matrix
    TYPE(RealVector_), INTENT(IN) :: Vec
    !! vector, its size equals the number of columns of `obj`
    TYPE(RealVector_) :: Ans
    !! product vector, one entry per row of `obj`
  END FUNCTION obj_MatMul3
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets all values of a `RealMatrix_` from a 2D array
!
! Copies the 2D array `val` into the values of `obj`.
!
! @note
! Allocate `obj` first, with the same shape as `val`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Set_test_1.F90)
!
! See also: [[obj_Set2]], [[obj_Set6]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set1(obj, val)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to set
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! new values, same shape as `obj`
  END SUBROUTINE obj_Set1
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets one entry of a `RealMatrix_`
!
! Sets the entry in row `Row` and column `Col` of `obj` to `Val`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Set_test_1.F90)
!
! See also: [[obj_Set3]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set2(obj, Val, Row, Col)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to set
    REAL(DFP), INTENT(IN) :: Val
    !! new value
    INTEGER(I4B), INTENT(IN) :: Col, Row
    !! column and row of the entry
  END SUBROUTINE obj_Set2
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets a block of a `RealMatrix_` from a 2D array
!
! Sets the entries of `obj` at the rows `Row` and columns `Col`.
! The entry in row `Row(i)` and column `Col(j)` gets `Val(i, j)`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Set_test_1.F90)
!
! See also: [[obj_Set2]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set3(obj, Val, Row, Col)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to set
    REAL(DFP), INTENT(IN) :: Val(:, :)
    !! new values, shape `[SIZE(Row), SIZE(Col)]`
    INTEGER(I4B), INTENT(IN) :: Col(:), Row(:)
    !! columns and rows to set
  END SUBROUTINE obj_Set3
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets a diagonal, a row or a column of a `RealMatrix_`
!
! Copies the vector `val` into one diagonal, row or column of `obj`.
! The argument `extraOption` selects which one.
!
! - `MATRIX_DIAGONAL`: sets the diagonal number `indx`.
!   The value `0` is the main diagonal.
!   Positive values are above it and negative values are below it.
! - `MATRIX_ROW`: sets row `indx`, starting at column 1.
! - `MATRIX_COLUMN`: sets column `indx`, starting at row 1.
!
! The matrix may be rectangular. A diagonal holds only the entries
! inside the matrix, and `val` fills them in order.
! Extra entries of `val` are not used.
!
! If `extraOption` has any other value, nothing happens.
! For a row or a column, nothing happens when `indx` is larger than the
! number of rows or columns.
!
! Examples
!
! - [test 2](|base|RealMatrix/examples/Set_test_2.F90)
! - [test 4](|base|RealMatrix/examples/Set_test_4.F90)
!
! See also: [[obj_Set5]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set4(obj, val, indx, extraOption)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to set
    REAL(DFP), INTENT(IN) :: val(:)
    !! new values, one per entry of the diagonal, row or column
    INTEGER(I4B), INTENT(IN) :: indx
    !! diagonal number, row number or column number
    INTEGER(I4B), INTENT(IN) :: extraOption
    !! `MATRIX_DIAGONAL`, `MATRIX_ROW` or `MATRIX_COLUMN`
  END SUBROUTINE obj_Set4
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets several diagonals, rows or columns of a `RealMatrix_`
!
! Copies the columns or rows of `val` into several diagonals, rows or
! columns of `obj`. The argument `extraOption` selects which.
!
! - `MATRIX_DIAGONAL`: column `j` of `val` goes to diagonal `indx(j)`.
!   The value `0` is the main diagonal.
! - `MATRIX_ROW`: row `j` of `val` goes to row `indx(j)` of `obj`.
! - `MATRIX_COLUMN`: column `j` of `val` goes to column `indx(j)` of
!   `obj`.
!
! The matrix may be rectangular. A diagonal holds only the entries
! inside the matrix. Extra entries of `val(:, j)` are not used.
!
! If `extraOption` has any other value, nothing happens.
!
! @note
! For `MATRIX_ROW`, `val` needs one row per entry of `indx` and one
! column per column of `obj`. For `MATRIX_COLUMN`, `val` needs one column
! per entry of `indx` and one row per row of `obj`.
! @endnote
!
! Examples
!
! - [test 5](|base|RealMatrix/examples/Set_test_5.F90)
! - [test 6](|base|RealMatrix/examples/Set_test_6.F90)
!   with rectangular matrices
!
! See also: [[obj_Set4]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set5(obj, val, indx, extraOption)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to set
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! new values, see the description for the shape
    INTEGER(I4B), INTENT(IN) :: indx(:), extraOption
    !! `indx`: diagonal, row or column numbers.
    !! `extraOption`: `MATRIX_DIAGONAL`, `MATRIX_ROW` or `MATRIX_COLUMN`
  END SUBROUTINE obj_Set5
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Sets all values of a `RealMatrix_` to one number
!
! Sets every entry of `obj` to the scalar `val`.
! It is also the assignment `obj = val`.
! The shape of `obj` does not change.
!
! Examples
!
! - [test 3](|base|RealMatrix/examples/Set_test_3.F90)
!
! See also: [[obj_Set1]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set6(obj, val)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to set
    REAL(DFP), INTENT(IN) :: val
    !! value for every entry
  END SUBROUTINE obj_Set6
END INTERFACE Set

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Set6
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                             Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-19
! summary: Combines a `RealMatrix_` with a scaled 2D array
!
! Updates all entries of `obj` using the array `val`, the number `scale`
! and the operator `op`.
!
! - `"+"`: `obj = obj + scale * val`
! - `"-"`: `obj = obj - scale * val`
! - `"*"`: `obj = scale * obj * val`, entry by entry
! - `"/"`: `obj = obj / (scale * val)`, entry by entry
!
! Any other `op` works like `"+"`.
!
! @note
! `val` must have the same shape as `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Add_test_1.F90)
!
! See also: [[obj_Add2]], [[obj_Add3]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add1(obj, val, scale, op)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to update
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! values to combine with `obj`, same shape as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! scaling for `val`
    CHARACTER(1), INTENT(IN) :: op
    !! operator symbol: `"+"`, `"-"`, `"*"` or `"/"`
  END SUBROUTINE obj_Add1
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Combines one entry of a `RealMatrix_` with a scaled number
!
! Updates the entry in row `row` and column `col` of `obj`.
! Write `a` for the current entry.
!
! - `"+"`: `a = a + scale * val`
! - `"-"`: `a = a - scale * val`
! - `"*"`: `a = scale * a * val`
! - `"/"`: `a = a / (scale * val)`
!
! Any other `op` works like `"+"`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Add_test_1.F90)
!
! See also: [[obj_Add1]], [[obj_Add3]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add2(obj, val, row, col, scale, op)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to update
    REAL(DFP), INTENT(IN) :: val
    !! value to combine with the entry
    REAL(DFP), INTENT(IN) :: scale
    !! scaling for `val`
    INTEGER(I4B), INTENT(IN) :: row
    !! row of the entry
    INTEGER(I4B), INTENT(IN) :: col
    !! column of the entry
    CHARACTER(1), INTENT(IN) :: op
    !! operator symbol: `"+"`, `"-"`, `"*"` or `"/"`
  END SUBROUTINE obj_Add2
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Combines a block of a `RealMatrix_` with a scaled 2D array
!
! Updates the entries of `obj` at the rows `row` and columns `col`.
! Write `a` for the entry in row `row(i)` and column `col(j)`.
! The list below gives the new value of `a` for each `op`.
!
! - `"+"`: `a = a + scale * val(i, j)`
! - `"-"`: `a = a - scale * val(i, j)`
! - `"*"`: `a = scale * a * val(i, j)`
! - `"/"`: `a = a / (scale * val(i, j))`
!
! Any other `op` works like `"+"`.
!
! Examples
!
! - [test 1](|base|RealMatrix/examples/Add_test_1.F90)
!
! See also: [[obj_Add1]], [[obj_Add2]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add3(obj, val, row, col, scale, op)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to update
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! values to combine, shape `[SIZE(row), SIZE(col)]`
    REAL(DFP), INTENT(IN) :: scale
    !! scaling for `val`
    INTEGER(I4B), INTENT(IN) :: row(:)
    !! rows to update
    INTEGER(I4B), INTENT(IN) :: col(:)
    !! columns to update
    CHARACTER(1), INTENT(IN) :: op
    !! operator symbol: `"+"`, `"-"`, `"*"` or `"/"`
  END SUBROUTINE obj_Add3
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Combines one diagonal, row or column of a `RealMatrix_` with
! a scaled vector
!
! Updates one diagonal, one row or one column of `obj` with the vector
! `val`. The `extraOption` argument selects which one:
!
! - `MATRIX_DIAGONAL`: the diagonal with offset `indx`.
! - `MATRIX_ROW`: the row number `indx`.
! - `MATRIX_COLUMN`: the column number `indx`.
!
! For a diagonal, `indx = 0` is the main diagonal. A positive `indx`
! selects a diagonal above it. A negative `indx` selects one below it.
!
! Write `a` for an entry of the selected line and `v` for the matching
! entry of `val`. The new value of `a` depends on `op`.
!
! - `"+"`: `a = a + scale * v`
! - `"-"`: `a = a - scale * v`
! - `"*"`: `a = a * scale * v`
! - `"/"`: `a = a / scale / v`
!
! For a row or a column, `val` fills the first `SIZE(val)` entries.
! The other entries stay unchanged.
!
! If `indx` is too large for a row or a column, nothing changes.
! The same holds for an unknown `op` or an unknown `extraOption`.
!
! The matrix may be rectangular. A diagonal holds only the entries
! inside the matrix.
!
! @note
! For a diagonal, `SIZE(val)` must be at least the length of the
! diagonal. The routine does not check this.
! @endnote
!
! Examples
!
! - [test 2](|base|RealMatrix/examples/Add_test_2.F90)
! - [test 4](|base|RealMatrix/examples/Add_test_4.F90)
!   with rectangular matrices
!
! See also: [[obj_Add5]], [[obj_Add1]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add4(obj, val, indx, extraOption, scale, &
                                  op)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to update
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to combine with the selected diagonal, row or column
    REAL(DFP), INTENT(IN) :: scale
    !! scaling for `val`
    INTEGER(I4B), INTENT(IN) :: indx
    !! diagonal offset, row number or column number
    INTEGER(I4B), INTENT(IN) :: extraOption
    !! `MATRIX_DIAGONAL`, `MATRIX_ROW` or `MATRIX_COLUMN`
    CHARACTER(1), INTENT(IN) :: op
    !! operator symbol: `"+"`, `"-"`, `"*"` or `"/"`
  END SUBROUTINE obj_Add4
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@AddMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-20
! summary: Combines several diagonals, rows or columns of a `RealMatrix_`
! with a scaled 2D array
!
! Updates several diagonals, rows or columns of `obj` at once.
! The `extraOption` argument selects the kind of line:
!
! - `MATRIX_DIAGONAL`: the diagonals with offsets `indx(j)`.
! - `MATRIX_ROW`: the rows with numbers `indx(j)`.
! - `MATRIX_COLUMN`: the columns with numbers `indx(j)`.
!
! The values for the `j`-th line come from `val(:, j)` for a diagonal or
! a column. They come from `val(j, :)` for a row.
!
! For a diagonal, `indx(j) = 0` is the main diagonal. A positive value
! selects a diagonal above it. A negative value selects one below it.
!
! Write `a` for an entry of a selected line and `v` for the matching
! entry of `val`. The new value of `a` depends on `op`.
!
! - `"+"`: `a = a + scale * v`
! - `"-"`: `a = a - scale * v`
! - `"*"`: `a = a * scale * v`
! - `"/"`: `a = a / scale / v`
!
! An unknown `op` or an unknown `extraOption` changes nothing.
!
! The matrix may be rectangular. A diagonal holds only the entries
! inside the matrix.
!
! @note
! The routine does not check the shape of `val` or the range of `indx`.
! For a row, `SIZE(val, 2)` must equal the number of columns of `obj`.
! For a column, `SIZE(val, 1)` must equal the number of rows of `obj`.
! @endnote
!
! Examples
!
! - [test 3](|base|RealMatrix/examples/Add_test_3.F90)
! - [test 4](|base|RealMatrix/examples/Add_test_4.F90)
!   with rectangular matrices
!
! See also: [[obj_Add4]], [[obj_Add3]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add5(obj, val, indx, extraoption, &
                                  scale, op)
    TYPE(RealMatrix_), INTENT(INOUT) :: obj
    !! matrix to update
    REAL(DFP), INTENT(IN) :: val(:, :)
    !! values to combine, one line of `obj` per index in `indx`
    REAL(DFP), INTENT(IN) :: scale
    !! scaling for `val`
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! diagonal offsets, row numbers or column numbers
    INTEGER(I4B), INTENT(IN) :: extraOption
    !! `MATRIX_DIAGONAL`, `MATRIX_ROW` or `MATRIX_COLUMN`
    CHARACTER(1), INTENT(IN) :: op
    !! operator symbol: `"+"`, `"-"`, `"*"` or `"/"`
  END SUBROUTINE obj_Add5
END INTERFACE Add

END MODULE RealMatrix_Method


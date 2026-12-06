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

MODULE RealVector_ConstructorMethods
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE
PRIVATE

PUBLIC :: Shape
PUBLIC :: SIZE
PUBLIC :: GetTotalDimension
PUBLIC :: SetTotalDimension
PUBLIC :: ALLOCATE
PUBLIC :: DEALLOCATE
PUBLIC :: Initiate
PUBLIC :: RANDOM_NUMBER
PUBLIC :: RealVector
PUBLIC :: RealVector_Pointer
PUBLIC :: Reallocate
PUBLIC :: isAllocated
PUBLIC :: isInitiated

!----------------------------------------------------------------------------
!                                                 isAllocated@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-11
! summary: Returns true if the vector is allocated
!
! This function checks whether the data array `obj%val` has memory.
! `isInitiated` is another name for `isAllocated`.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `obj%val` has memory
!
! Examples
!
! - [test 1](|base|RealVector/examples/IsAllocated_test_1.F90)
!
! See also: [[RealVector_Method:obj_Initiate1]]

INTERFACE isAllocated
  MODULE PURE FUNCTION obj_isAllocated(obj) RESULT(Ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector to check
    LOGICAL(LGT) :: ans
    !! true if the vector has memory
  END FUNCTION obj_isAllocated
END INTERFACE isAllocated

INTERFACE isInitiated
  MODULE PROCEDURE obj_isAllocated
END INTERFACE isInitiated

!----------------------------------------------------------------------------
!                                                          Shape@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Returns the shape of a `RealVector_`
!
! The shape has one entry, the number of values in the vector.
! It is zero if the vector is not allocated.
!
! Returns:
!   ans : INTEGER(I4B) - array of length 1 with the number of values
!
! Examples
!
! - [test 1](|base|RealVector/examples/Shape_test_1.F90)
!
! See also: [[RealVector_Method:obj_size]]

INTERFACE Shape
  MODULE PURE FUNCTION obj_shape(obj) RESULT(Ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B) :: Ans(1)
    !! the number of values in `obj`
  END FUNCTION obj_shape
END INTERFACE Shape

!----------------------------------------------------------------------------
!                                                           SIZE@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Returns the number of values in a `RealVector_`
!
! The result is zero if the vector is not allocated.
!
! A vector has one dimension, so `Dims` can only be 1.
! The result is the same with or without it.
! In debug mode, the routine stops with an error if `Dims` is not 1.
!
! `obj` can be of any type that extends `RealVector_`.
!
! Changes:
!   - 2026-12-06: `obj` is `CLASS(RealVector_)` instead of
!     `TYPE(RealVector_)`. A debug check of `Dims` is added.
!
! Returns:
!   ans : INTEGER(I4B) - number of values in `obj`
!
! Examples
!
! - [test 1](|base|RealVector/examples/Size_test_1.F90)
! - [test 2](|base|RealVector/examples/Size_test_2.F90)
!
! See also: [[RealVector_Method:obj_shape]]

INTERFACE Size
  MODULE PURE FUNCTION obj_size(obj, Dims) RESULT(Ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN), OPTIONAL :: Dims
    !! dimension number, must be 1 (checked in debug mode)
    INTEGER(I4B) :: Ans
    !! the number of values in `obj`
  END FUNCTION obj_size
END INTERFACE Size

!----------------------------------------------------------------------------
!                                                TotalDimension@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Returns the total dimension (rank) of a `RealVector_`
!
! This function returns the value stored in `obj%tDimension`.
! A new vector has total dimension 1.
!
! Returns:
!   ans : INTEGER(I4B) - total dimension of `obj`
!
! Examples
!
! - [test 1](|base|RealVector/examples/SetTotalDimension_test_1.F90)
!
! See also: [[RealVector_Method:RealVec_SetTotalDimension]]

INTERFACE GetTotalDimension
  MODULE PURE FUNCTION RealVec_GetTotalDimension(obj) RESULT(Ans)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B) :: ans
    !! total dimension of `obj`
  END FUNCTION RealVec_GetTotalDimension
END INTERFACE GetTotalDimension

!----------------------------------------------------------------------------
!                                             SetTotalDimension@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Sets the total dimension (rank) of a `RealVector_`
!
! This subroutine stores `tDimension` in `obj%tDimension`.
! It does not check the value and does not change the data.
!
! Examples
!
! - [test 1](|base|RealVector/examples/SetTotalDimension_test_1.F90)
!
! See also: [[RealVector_Method:RealVec_GetTotalDimension]]

INTERFACE SetTotalDimension
  MODULE PURE SUBROUTINE RealVec_SetTotalDimension(obj, tDimension)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: tDimension
    !! the new total dimension
  END SUBROUTINE RealVec_SetTotalDimension
END INTERFACE SetTotalDimension

!----------------------------------------------------------------------------
!                                                   Allocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Allocates memory for a `RealVector_`
!
! This subroutine allocates `obj%val(1:Dims)`.
! It sets all values to zero.
! It also sets the total dimension of `obj` to 1.
!
! If `obj%val` already has bounds `1:Dims`, it sets the values to zero.
! If the size differs or the lower bound is not 1, it allocates the
! array again.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Allocate_test_1.F90)
! - [test 2](|base|RealVector/examples/Allocate_test_2.F90)
!
! See also: [[RealVector_Method:obj_Initiate1]],
! [[RealVector_Method:obj_Deallocate]]

INTERFACE ALLOCATE
  MODULE PURE SUBROUTINE obj_Allocate(obj, Dims)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector to allocate
    INTEGER(I4B), INTENT(IN) :: Dims
    !! number of values, zero gives an empty allocated array
  END SUBROUTINE obj_Allocate
END INTERFACE ALLOCATE

!----------------------------------------------------------------------------
!                                                   Reallocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Resizes an array of `RealVector_` objects to `row` items
!
! This subroutine works on an array of vectors, not on one vector.
!
! 1. If `obj` is not allocated, it allocates `row` items.
! 2. If `obj` has a different size, it frees `obj` and allocates `row`
!    new items. The old items no longer exist.
! 3. If `obj` already has `row` items, it does nothing.
!
! The new items are not allocated. Call `Initiate` on each item to
! give it values.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Reallocate_test_1.F90)
!
! See also: [[RealVector_Method:obj_Initiate2]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE obj_Reallocate(obj, row)
    TYPE(RealVector_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of vectors, allocated on return with `row` items
    INTEGER(I4B), INTENT(IN) :: row
    !! the required number of items
  END SUBROUTINE obj_Reallocate
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                 Deallocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Frees the data of a `RealVector_`
!
! This subroutine deallocates `obj%val` if it has memory.
! It does nothing otherwise.
! It does not change `obj%tDimension`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Deallocate_test_1.F90)
!
! See also: [[RealVector_Method:obj_Allocate]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector to free
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Allocates a `RealVector_` with `tSize` values
!
! This subroutine allocates `obj%val` with `tSize` values.
! It sets all values to zero.
! It does the same as `ALLOCATE(obj, tSize)`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Initiate_test_1.F90)
!
! See also: [[RealVector_Method:obj_Allocate]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_initiate1(obj, tSize)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector to allocate
    INTEGER(I4B), INTENT(IN) :: tSize
    !! number of values
  END SUBROUTINE obj_initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Allocates an array of `RealVector_` with given item sizes
!
! This subroutine creates an array of vectors.
! Item `i` of `obj` gets `tSize(i)` values, all set to zero.
!
! 1. If `obj` has no memory, or its size is not `SIZE(tSize)`, it
!    allocates `obj` again with `SIZE(tSize)` items.
! 2. It allocates each item `obj(i)` with `tSize(i)` values.
!
! @note
! `SIZE(obj)` equals `SIZE(tSize)` on return.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Initiate_test_1.F90)
!
! See also: [[RealVector_Method:obj_Reallocate]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate2(obj, tSize)
    TYPE(RealVector_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of vectors, `SIZE(obj) = SIZE(tSize)` on return
    INTEGER(I4B), INTENT(IN) :: tSize(:)
    !! number of values of each item
  END SUBROUTINE obj_Initiate2
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-27
! summary: Allocates a `RealVector_` with index range `a:b`
!
! This subroutine allocates `obj%val` with the index range `a:b`.
! It sets all values to zero.
! It also sets the total dimension of `obj` to 1.
!
! If `obj%val` already has data, it frees the old data first.
! If `b` is less than `a`, the vector is empty.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Initiate_test_1.F90)
!
! See also: [[RealVector_Method:obj_Initiate1]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate3(obj, a, b)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector to allocate
    INTEGER(I4B), INTENT(IN) :: a, b
    !! lower bound `a` and upper bound `b` of `obj%val`
  END SUBROUTINE obj_Initiate3
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Allocates a `RealVector_` with the size given by a `DOF_`
!
! This subroutine allocates `obj%val` with one value for each degree of
! freedom at each node of `dofobj`. The size covers all physical
! variables of `dofobj`.
! It sets the values to zero.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Initiate_test_2.F90)
!
! See also: [[RealVector_Method:obj_Initiate1]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate4(obj, dofobj)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector to allocate
    CLASS(DOF_), INTENT(IN) :: dofobj
    !! the degree of freedom object that gives the size
  END SUBROUTINE obj_Initiate4
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-10
! summary: Allocates an array of `RealVector_`, one per degree of freedom
!
! This subroutine creates one vector for each degree of freedom of
! `dofobj`. Item `idof` of `obj` holds the nodal values of degree of
! freedom `idof`. Its size is the number of nodes that `dofobj` stores for
! the physical variable of that degree of freedom.
! It sets all values to zero.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Initiate_test_2.F90)
!
! See also: [[RealVector_Method:obj_Initiate2]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate5(obj, dofobj)
    TYPE(RealVector_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of vectors, one item per degree of freedom
    CLASS(DOF_), INTENT(IN) :: dofobj
    !! the degree of freedom object that gives the sizes
  END SUBROUTINE obj_Initiate5
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                  Random_number@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Fills a `RealVector_` of size `tsize` with random numbers
!
! This subroutine allocates `obj%val` with `tsize` values.
! Then it fills `obj%val` with random numbers in the range [0, 1).
!
! Examples
!
! - [test 1](|base|RealVector/examples/Random_Number_test_1.F90)
!
! See also: [[RealVector_Method:obj_Initiate1]]

INTERFACE RANDOM_NUMBER
  MODULE SUBROUTINE obj_Random_Number1(obj, tsize)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! the vector to fill
    INTEGER(I4B), INTENT(IN) :: tsize
    !! number of values
  END SUBROUTINE obj_Random_Number1
END INTERFACE RANDOM_NUMBER

!----------------------------------------------------------------------------
!                                                  Random_number@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Fills an array of `RealVector_` with random numbers
!
! This subroutine creates an array of vectors.
! Item `i` of `obj` gets `tsize(i)` values.
! Each value is a random number in the range [0, 1).
!
! 1. If `obj` has no memory, or its size is not `SIZE(tsize)`, it
!    allocates `obj` again with `SIZE(tsize)` items.
! 2. It fills each item `obj(i)` with `tsize(i)` random numbers.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Random_Number_test_1.F90)
!
! See also: [[RealVector_Method:obj_Initiate2]]

INTERFACE RANDOM_NUMBER
  MODULE SUBROUTINE obj_Random_Number2(obj, tsize)
    TYPE(RealVector_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! array of vectors, `SIZE(obj) = SIZE(tsize)` on return
    INTEGER(I4B), INTENT(IN) :: tsize(:)
    !! number of values of each item
  END SUBROUTINE obj_Random_Number2
END INTERFACE RANDOM_NUMBER

!----------------------------------------------------------------------------
!                                                    RealVector@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a `RealVector_` with `tSize` values
!
! This function returns a vector with `tSize` values, all set to zero.
!
! Returns:
!   obj : `RealVector_` - the new vector
!
! Examples
!
! - [test 1](|base|RealVector/examples/RealVector_test_1.F90)
!
! See also: [[RealVector_Method:obj_Constructor2]],
! [[RealVector_Method:obj_Constructor3]]

INTERFACE RealVector
  MODULE PURE FUNCTION obj_Constructor1(tSize) RESULT(obj)
    TYPE(RealVector_) :: obj
    !! the new vector
    INTEGER(I4B), INTENT(IN) :: tSize
    !! number of values
  END FUNCTION obj_Constructor1
END INTERFACE RealVector

!----------------------------------------------------------------------------
!                                                     RealVector@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a `RealVector_` copied from an integer array
!
! This function returns a vector of size `SIZE(Val)`.
! It converts each integer in `Val` to a real number.
!
! Returns:
!   obj : `RealVector_` - the new vector
!
! Examples
!
! - [test 1](|base|RealVector/examples/RealVector_test_1.F90)
!
! See also: [[RealVector_Method:obj_Constructor1]],
! [[RealVector_Method:obj_Constructor3]]

INTERFACE RealVector
  MODULE PURE FUNCTION obj_Constructor2(Val) RESULT(obj)
    TYPE(RealVector_) :: obj
    !! the new vector
    INTEGER(I4B), INTENT(IN) :: Val(:)
    !! the integer values to copy
  END FUNCTION obj_Constructor2
END INTERFACE RealVector

!----------------------------------------------------------------------------
!                                                    RealVector@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a `RealVector_` copied from a real array
!
! This function returns a vector of size `SIZE(Val)`.
! It copies the values of `Val` into the vector.
!
! Returns:
!   obj : `RealVector_` - the new vector
!
! Examples
!
! - [test 1](|base|RealVector/examples/RealVector_test_1.F90)
!
! See also: [[RealVector_Method:obj_Constructor1]],
! [[RealVector_Method:obj_Constructor2]]

INTERFACE RealVector
  MODULE PURE FUNCTION obj_Constructor3(Val) RESULT(obj)
    TYPE(RealVector_) :: obj
    !! the new vector
    REAL(DFP), INTENT(IN) :: Val(:)
    !! the real values to copy
  END FUNCTION obj_Constructor3
END INTERFACE RealVector

!----------------------------------------------------------------------------
!                                             RealVector_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a pointer to a new `RealVector_` with `tSize` values
!
! This function creates a vector with `tSize` values, all set to zero.
! It returns a pointer to the new vector.
!
! @warning
! The caller owns the pointer. Deallocate it when it is no longer needed.
! @endwarning
!
! Returns:
!   obj : `CLASS(RealVector_), POINTER` - the new vector
!
! Examples
!
! - [test 1](|base|RealVector/examples/RealVector_Pointer_test_1.F90)
!
! See also: [[RealVector_Method:obj_Constructor1]]

INTERFACE RealVector_Pointer
  MODULE PURE FUNCTION obj_Constructor_1(tSize) RESULT(obj)
    CLASS(RealVector_), POINTER :: obj
    !! pointer to the new vector
    INTEGER(I4B), INTENT(IN) :: tSize
    !! number of values
  END FUNCTION obj_Constructor_1
END INTERFACE RealVector_Pointer

!----------------------------------------------------------------------------
!                                             RealVector_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a pointer to a new `RealVector_` copied from integers
!
! This function creates a vector of size `SIZE(Val)`.
! It converts each integer in `Val` to a real number.
! It returns a pointer to the new vector.
!
! @warning
! The caller owns the pointer. Deallocate it when it is no longer needed.
! @endwarning
!
! Returns:
!   obj : `CLASS(RealVector_), POINTER` - the new vector
!
! Examples
!
! - [test 1](|base|RealVector/examples/RealVector_Pointer_test_1.F90)
!
! See also: [[RealVector_Method:obj_Constructor_1]]

INTERFACE RealVector_Pointer
  MODULE PURE FUNCTION obj_Constructor_2(Val) RESULT(obj)
    CLASS(RealVector_), POINTER :: obj
    !! pointer to the new vector
    INTEGER(I4B), INTENT(IN) :: Val(:)
    !! the integer values to copy
  END FUNCTION obj_Constructor_2
END INTERFACE RealVector_Pointer

!----------------------------------------------------------------------------
!                                             RealVector_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Returns a pointer to a new `RealVector_` copied from reals
!
! This function creates a vector of size `SIZE(Val)`.
! It copies the values of `Val` into the vector.
! It returns a pointer to the new vector.
!
! @warning
! The caller owns the pointer. Deallocate it when it is no longer needed.
! @endwarning
!
! Returns:
!   obj : `CLASS(RealVector_), POINTER` - the new vector
!
! Examples
!
! - [test 1](|base|RealVector/examples/RealVector_Pointer_test_1.F90)
!
! See also: [[RealVector_Method:obj_Constructor_1]],
! [[RealVector_Method:obj_Constructor_2]]

INTERFACE RealVector_Pointer
  MODULE PURE FUNCTION obj_Constructor_3(Val) RESULT(obj)
    CLASS(RealVector_), POINTER :: obj
    !! pointer to the new vector
    REAL(DFP), INTENT(IN) :: Val(:)
    !! the real values to copy
  END FUNCTION obj_Constructor_3
END INTERFACE RealVector_Pointer

END MODULE RealVector_ConstructorMethods

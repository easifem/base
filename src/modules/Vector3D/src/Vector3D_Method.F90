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
! date: 2021-02-24
! summary: Methods for the [[Vector3D_]] data type
!
! This module holds the methods for [[Vector3D_]], a vector with three
! real components. The methods live in two submodules.
!
! - `Vector3D_Method@Constructor.F90` creates, copies and resets a vector.
! - `Vector3D_Method@Misc.F90` holds the other methods.

MODULE Vector3D_Method
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: stdout
IMPLICIT NONE

PRIVATE

!----------------------------------------------------------------------------
!                                                          Shape@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Returns the shape of a [[Vector3D_]]
!
! This function returns the shape of `obj`.
! The shape is always `[3]`, because a [[Vector3D_]] has three
! components.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Shape_test_1.F90)
!
! See also: [[Vector3D_Method:get_size]]

INTERFACE
  MODULE PURE FUNCTION get_shape(obj) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B) :: Ans(1)
    !! the shape, always `[3]`
  END FUNCTION get_shape
END INTERFACE

INTERFACE Shape
  MODULE PROCEDURE get_shape
END INTERFACE Shape

PUBLIC :: Shape

!----------------------------------------------------------------------------
!                                                           SIZE@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Returns the size of a [[Vector3D_]]
!
! This function returns the number of components of `obj`.
! The result is always 3.
!
! @note
! `Dims` must be 1, because `obj` has one dimension.
! A debug build stops the program with `ERROR STOP` for another value.
! @endnote
!
! Changes:
!   - 2026-12-11: A debug build checks `Dims`
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Size_test_1.F90)
!
! See also: [[Vector3D_Method:get_shape]]

INTERFACE
  MODULE PURE FUNCTION get_size(obj, Dims) RESULT(Ans)
    TYPE(Vector3D_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN), OPTIONAL :: Dims
    !! dimension, must be 1
    INTEGER(I4B) :: Ans
    !! the size, always 3
  END FUNCTION get_size
END INTERFACE

INTERFACE SIZE
  MODULE PROCEDURE get_size
END INTERFACE SIZE

PUBLIC :: SIZE

!----------------------------------------------------------------------------
!                                                TotalDimension@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Returns the total dimension of a [[Vector3D_]]
!
! This function returns the total dimension of `obj`.
! The total dimension is the rank of the array that `obj` stands for.
! The component `obj%tDimension` holds it, and its default is 1.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/GetTotalDimension_test_1.F90)
!
! See also: [[Vector3D_Method:Vec3D_setTotalDimension]]

INTERFACE
  MODULE PURE FUNCTION Vec3D_getTotalDimension(obj) RESULT(Ans)
    TYPE(Vector3D_), INTENT(IN) :: obj
    !! the vector
    INTEGER(I4B) :: ans
    !! the total dimension
  END FUNCTION Vec3D_getTotalDimension
END INTERFACE

INTERFACE getTotalDimension
  MODULE PROCEDURE Vec3D_getTotalDimension
END INTERFACE getTotalDimension

PUBLIC :: getTotalDimension

!----------------------------------------------------------------------------
!                                             setTotalDimension@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Sets the total dimension of a [[Vector3D_]]
!
! This subroutine stores `tDimension` in `obj%tDimension`.
! It does not check the value.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/SetTotalDimension_test_1.F90)
!
! See also: [[Vector3D_Method:Vec3D_getTotalDimension]]

INTERFACE
  MODULE PURE SUBROUTINE Vec3D_setTotalDimension(obj, tDimension)
    CLASS(Vector3D_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: tDimension
    !! the new total dimension
  END SUBROUTINE Vec3D_setTotalDimension
END INTERFACE

INTERFACE setTotalDimension
  MODULE PROCEDURE Vec3D_setTotalDimension
END INTERFACE setTotalDimension

PUBLIC :: setTotalDimension

!----------------------------------------------------------------------------
!                                                   Allocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Prepares a [[Vector3D_]] for use
!
! A [[Vector3D_]] has fixed storage, so this routine allocates nothing.
! It sets the three components of `obj` to zero.
! It also sets the total dimension to 1.
!
! @note
! The routine ignores `Dims`.
! @endnote
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Allocate_test_1.F90)
!
! See also: [[Vector3D_Method:Deallocate_Data]]

INTERFACE
  MODULE PURE SUBROUTINE Allocate_Data(obj, Dims)
    CLASS(Vector3D_), INTENT(INOUT) :: obj
    !! the vector
    INTEGER(I4B), INTENT(IN) :: Dims
    !! not used
  END SUBROUTINE Allocate_Data
END INTERFACE

INTERFACE ALLOCATE
  MODULE PROCEDURE Allocate_Data
END INTERFACE ALLOCATE

PUBLIC :: ALLOCATE

!----------------------------------------------------------------------------
!                                                 Deallocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Resets a [[Vector3D_]]
!
! This subroutine sets the three components of `obj` to zero.
! It also sets the total dimension to 1.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Deallocate_test_1.F90)
!
! See also: [[Vector3D_Method:Allocate_Data]]

INTERFACE
  MODULE PURE SUBROUTINE Deallocate_Data(obj)
    CLASS(Vector3D_), INTENT(INOUT) :: obj
    !! the vector
  END SUBROUTINE Deallocate_Data
END INTERFACE

INTERFACE DEALLOCATE
  MODULE PROCEDURE Deallocate_Data
END INTERFACE DEALLOCATE

PUBLIC :: DEALLOCATE

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Initiates a [[Vector3D_]] from a real vector
!
! This routine copies the values of `Val` into the components of `obj`.
! If `Val` has fewer than three entries, the routine sets the other
! components to zero.
! If `Val` has more than three entries, the routine uses only the first
! three.
! It also sets the total dimension to 1.
!
! Changes:
!   - 2026-12-11: An empty `Val` gives the zero vector
!   - 2026-12-11: Sets the total dimension to 1
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Initiate_test_1.F90)
! - [test 3](|base|Vector3D/examples/Initiate_test_3.F90)
! - [test 4](|base|Vector3D/examples/Initiate_test_4.F90)
!
! See also: [[Vector3D_Method:initiate_obj_from_obj]]

INTERFACE
  MODULE PURE SUBROUTINE initiate_obj_from_val(obj, Val)
    CLASS(Vector3D_), INTENT(INOUT) :: obj
    !! the vector to initiate
    REAL(DFP), INTENT(IN) :: Val(:)
    !! values of the components, of any size
  END SUBROUTINE initiate_obj_from_val
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Initiates a [[Vector3D_]] from another [[Vector3D_]]
!
! This routine copies the three components of `Anotherobj` into `obj`.
! It also copies the total dimension.
!
! Changes:
!   - 2026-12-11: Copies the total dimension
!
! Examples
!
! - [test 2](|base|Vector3D/examples/Initiate_test_2.F90)
! - [test 4](|base|Vector3D/examples/Initiate_test_4.F90)
!
! See also: [[Vector3D_Method:initiate_obj_from_val]]

INTERFACE
  MODULE PURE SUBROUTINE initiate_obj_from_obj(obj, Anotherobj)
    CLASS(Vector3D_), INTENT(INOUT) :: obj
    !! the vector to initiate
    CLASS(Vector3D_), INTENT(IN) :: Anotherobj
    !! the vector to copy from
  END SUBROUTINE initiate_obj_from_obj
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Initiates a [[Vector3D_]]
!
! This generic routine has two forms.
!
! - `Initiate(obj, Val)` sets the components from a real vector.
!   See [[Vector3D_Method:initiate_obj_from_val]].
! - `Initiate(obj, Anotherobj)` copies another [[Vector3D_]].
!   See [[Vector3D_Method:initiate_obj_from_obj]].
!
! See also: [[Vector3D_Method:initiate_obj_from_val]],
! [[Vector3D_Method:initiate_obj_from_obj]]

INTERFACE Initiate
  MODULE PROCEDURE initiate_obj_from_val, initiate_obj_from_obj
END INTERFACE Initiate

PUBLIC :: Initiate

!----------------------------------------------------------------------------
!                                                          COPY@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Copies one [[Vector3D_]] into another
!
! `COPY(obj, Anotherobj)` copies the three components of `Anotherobj`
! into `obj`.
! It also copies the total dimension.
!
! Changes:
!   - 2026-12-11: Copies the total dimension
!
! Examples
!
! - [test 2](|base|Vector3D/examples/Initiate_test_2.F90)
! - [test 4](|base|Vector3D/examples/Initiate_test_4.F90)
!
! See also: [[Vector3D_Method:initiate_obj_from_obj]]

INTERFACE COPY
  MODULE PROCEDURE initiate_obj_from_obj
END INTERFACE COPY

PUBLIC :: COPY

!----------------------------------------------------------------------------
!                                                    Assignment@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Assigns a [[Vector3D_]] from a vector or another [[Vector3D_]]
!
! This generic assignment has two forms.
!
! - `obj = Anotherobj` copies another [[Vector3D_]].
! - `obj = Val` sets the components from a real vector.
!
! The first form copies the total dimension.
! The second form sets it to 1.
!
! Changes:
!   - 2026-12-11: The assignment also sets the total dimension
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Assignment_test_1.F90)
! - [test 4](|base|Vector3D/examples/Initiate_test_4.F90)
!
! See also: [[Vector3D_Method:initiate_obj_from_obj]],
! [[Vector3D_Method:initiate_obj_from_val]]

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE initiate_obj_from_obj, initiate_obj_from_val
END INTERFACE

PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                       Vector3D@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Creates a [[Vector3D_]] from a real vector
!
! This function returns a [[Vector3D_]] built from `Val`.
! If `Val` has fewer than three entries, the other components are zero.
! If `Val` has more than three entries, it uses only the first three.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Vector3D_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Constructor1(Val) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: Val(:)
    !! values of the components, of any size
    TYPE(Vector3D_) :: Ans
    !! the new vector
  END FUNCTION Constructor1
END INTERFACE

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Creates a [[Vector3D_]]
!
! This generic function has one form.
! `Vector3D(Val)` creates a vector from a real vector.
!
! See also: [[Vector3D_Method:Constructor1]]

INTERFACE Vector3D
  MODULE PROCEDURE Constructor1
END INTERFACE Vector3D

PUBLIC :: Vector3D

!----------------------------------------------------------------------------
!                                              Vector3D_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Returns a pointer to a new [[Vector3D_]] made from a real vector
!
! This function allocates a new [[Vector3D_]] and returns a pointer to it.
! It copies the values of `Val` into the components.
! If `Val` has fewer than three entries, the other components are zero.
! If `Val` has more than three entries, it uses only the first three.
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Vector3D_Pointer_test_1.F90)
!
! See also: [[Vector3D_Method:Constructor_2]]

INTERFACE
  MODULE FUNCTION Constructor_1(Val) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: Val(:)
    !! values of the components, of any size
    CLASS(Vector3D_), POINTER :: Ans
    !! pointer to the new vector
  END FUNCTION Constructor_1
END INTERFACE

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Returns a pointer to a new copy of a [[Vector3D_]]
!
! This function allocates a new [[Vector3D_]] and returns a pointer to it.
! It copies the three components of `obj` into the new vector.
! It also copies the total dimension.
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Changes:
!   - 2026-12-11: Copies the total dimension
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Vector3D_Pointer_test_1.F90)
! - [test 4](|base|Vector3D/examples/Initiate_test_4.F90)
!
! See also: [[Vector3D_Method:Constructor_1]]

INTERFACE
  MODULE FUNCTION Constructor_2(obj) RESULT(Ans)
    TYPE(Vector3D_), INTENT(IN) :: obj
    !! the vector to copy
    CLASS(Vector3D_), POINTER :: Ans
    !! pointer to the new vector
  END FUNCTION Constructor_2
END INTERFACE

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Returns a pointer to a new [[Vector3D_]]
!
! This generic function has two forms.
!
! - `Vector3D_Pointer(Val)` uses a real vector.
!   See [[Vector3D_Method:Constructor_1]].
! - `Vector3D_Pointer(obj)` copies another [[Vector3D_]].
!   See [[Vector3D_Method:Constructor_2]].
!
! See also: [[Vector3D_Method:Constructor_1]],
! [[Vector3D_Method:Constructor_2]]

INTERFACE Vector3D_Pointer
  MODULE PROCEDURE Constructor_1, Constructor_2
END INTERFACE Vector3D_Pointer

PUBLIC :: Vector3D_Pointer

!----------------------------------------------------------------------------
!                                                       Display@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Displays a [[Vector3D_]]
!
! This routine prints the message `Msg` and then the three components
! of `obj`.
! It writes to the unit `UnitNo`, or to standard output by default.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Display_obj(obj, Msg, UnitNo)
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! the vector to display
    CHARACTER(LEN=*), INTENT(IN) :: Msg
    !! message printed before the vector
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: UnitNo
    !! unit number of the output, default is standard output
  END SUBROUTINE Display_obj
END INTERFACE

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Displays a [[Vector3D_]]
!
! This generic routine has one form.
! `Display(obj, Msg, UnitNo)` prints a [[Vector3D_]].
!
! See also: [[Vector3D_Method:Display_obj]]

INTERFACE Display
  MODULE PROCEDURE Display_obj
END INTERFACE Display

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                          DOT_PRODUCT@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Dot product of two [[Vector3D_]] objects
!
! Returns the scalar product of `obj1` and `obj2`.
!
! Returns:
!   Ans : REAL(DFP) - dot product of `obj1` and `obj2`
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Dot_Product_test_1.F90)
!
! See also: [[dot_product_2]], [[dot_product_4]]

INTERFACE
  MODULE PURE FUNCTION dot_product_1(obj1, obj2) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj1
    !! first vector
    CLASS(Vector3D_), INTENT(IN) :: obj2
    !! second vector
    REAL(DFP) :: Ans
    !! dot product
  END FUNCTION dot_product_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           DOT_PRODUCT@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Dot product of a [[Vector3D_]] and a real vector
!
! Returns the scalar product of `obj` and `Val`.
!
! If `Val` has more than 3 entries, the routine reads only the first 3.
! If `Val` has fewer than 3 entries, the missing entries count as zero.
!
! Returns:
!   Ans : REAL(DFP) - dot product of `obj` and `Val`
!
! Examples
!
! - [test 2](|base|Vector3D/examples/Dot_Product_test_2.F90)
!
! See also: [[dot_product_1]], [[dot_product_3]]

INTERFACE
  MODULE PURE FUNCTION dot_product_2(obj, Val) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! first vector
    REAL(DFP), INTENT(IN) :: Val(:)
    !! second vector, used as a 3D vector as described above
    REAL(DFP) :: Ans
    !! dot product
  END FUNCTION dot_product_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          DOT_PRODUCT@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Dot product of a real vector and a [[Vector3D_]]
!
! Returns the scalar product of `vec` and `obj`.
! The result equals that of [[dot_product_2]] with the arguments swapped.
!
! If `vec` has more than 3 entries, the routine reads only the first 3.
! If `vec` has fewer than 3 entries, the missing entries count as zero.
!
! Changes:
!   - 2026-12-11: Also available as `DOT_PRODUCT(vec, obj)`
!
! Returns:
!   Ans : REAL(DFP) - dot product of `vec` and `obj`
!
! Examples
!
! - [test 3](|base|Vector3D/examples/Dot_Product_test_3.F90)
! - [test 5](|base|Vector3D/examples/Dot_Product_test_5.F90)
!
! See also: [[dot_product_2]]

INTERFACE
  MODULE PURE FUNCTION dot_product_3(vec, obj) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: vec(:)
    !! first vector, used as a 3D vector as described above
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! second vector
    REAL(DFP) :: Ans
    !! dot product
  END FUNCTION dot_product_3
END INTERFACE

!----------------------------------------------------------------------------
!                                                          DOT_PRODUCT@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Box product (scalar triple product) of three [[Vector3D_]]
!
! Returns the box product of `u`, `v` and `w`.
! It is the dot product of `u` with the vector product of `v` and `w`.
!
! Returns:
!   Ans : REAL(DFP) - box product
!
! Formula:
!   $$ Ans = \mathbf{u} \cdot (\mathbf{v} \times \mathbf{w}) $$
!
! Examples
!
! - [test 4](|base|Vector3D/examples/Dot_Product_test_4.F90)
!
! See also: [[vector_product_1]]

INTERFACE
  MODULE PURE FUNCTION dot_product_4(u, v, w) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: u
    !! first vector
    CLASS(Vector3D_), INTENT(IN) :: v
    !! second vector
    CLASS(Vector3D_), INTENT(IN) :: w
    !! third vector
    REAL(DFP) :: Ans
    !! box product
  END FUNCTION dot_product_4
END INTERFACE

!----------------------------------------------------------------------------
!                                                          DOT_PRODUCT@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Generic dot product for [[Vector3D_]]
!
! `DOT_PRODUCT` accepts these argument lists.
!
! - Two [[Vector3D_]] objects: [[dot_product_1]].
! - A [[Vector3D_]] and a real vector: [[dot_product_2]].
! - A real vector and a [[Vector3D_]]: [[dot_product_3]].
! - Three [[Vector3D_]] objects, the box product: [[dot_product_4]].
!
! Changes:
!   - 2026-12-11: Added the form with a real vector first
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Dot_Product_test_1.F90)
! - [test 2](|base|Vector3D/examples/Dot_Product_test_2.F90)
! - [test 4](|base|Vector3D/examples/Dot_Product_test_4.F90)
! - [test 5](|base|Vector3D/examples/Dot_Product_test_5.F90)

INTERFACE DOT_PRODUCT
  MODULE PROCEDURE dot_product_1, dot_product_2, dot_product_3, &
    dot_product_4
END INTERFACE DOT_PRODUCT

PUBLIC :: DOT_PRODUCT

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Infix operator `.DOT.` for the dot product
!
! Writes the dot product of two operands as `a .DOT. b`.
! The operands can be two [[Vector3D_]] objects.
! They can also be a [[Vector3D_]] and a real vector in either order.
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Dot_Product_test_1.F90)
! - [test 2](|base|Vector3D/examples/Dot_Product_test_2.F90)
! - [test 3](|base|Vector3D/examples/Dot_Product_test_3.F90)
!
! See also: [[dot_product_1]], [[dot_product_2]], [[dot_product_3]]

INTERFACE OPERATOR(.DOT.)
  MODULE PROCEDURE dot_product_1, dot_product_2, dot_product_3
END INTERFACE

PUBLIC :: OPERATOR(.DOT.)

!----------------------------------------------------------------------------
!                                                       Vector_Product@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Vector product of two [[Vector3D_]] objects
!
! Returns the cross product of `obj1` and `obj2` as a [[Vector3D_]].
!
! Returns:
!   Ans : [[Vector3D_]] - vector product `obj1 x obj2`
!
! Formula:
!   $$ Ans = \mathbf{obj1} \times \mathbf{obj2} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Vector_Product_test_1.F90)
!
! See also: [[vector_product_2]], [[vector_product_4]]

INTERFACE
  MODULE PURE FUNCTION vector_product_1(obj1, obj2) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj1
    !! first vector
    CLASS(Vector3D_), INTENT(IN) :: obj2
    !! second vector
    TYPE(Vector3D_) :: Ans
    !! vector product
  END FUNCTION vector_product_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Vector_Product@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Vector product of a [[Vector3D_]] and a real vector
!
! Returns the cross product of `obj` and `Val` as a [[Vector3D_]].
!
! If `Val` has more than 3 entries, the routine reads only the first 3.
! If `Val` has fewer than 3 entries, the missing entries count as zero.
!
! Returns:
!   Ans : [[Vector3D_]] - vector product `obj x Val`
!
! Examples
!
! - [test 2](|base|Vector3D/examples/Vector_Product_test_2.F90)
!
! See also: [[vector_product_1]], [[vector_product_3]]

INTERFACE
  MODULE PURE FUNCTION vector_product_2(obj, Val) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! first vector
    REAL(DFP), INTENT(IN) :: Val(:)
    !! second vector, used as a 3D vector as described above
    TYPE(Vector3D_) :: Ans
    !! vector product
  END FUNCTION vector_product_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Vector_Product@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Vector product of a real vector and a [[Vector3D_]]
!
! Returns the cross product of `vec` and `obj` as a [[Vector3D_]].
!
! If `vec` has more than 3 entries, the routine reads only the first 3.
! If `vec` has fewer than 3 entries, the missing entries count as zero.
!
! Changes:
!   - 2026-12-11: Fixed the sign of the result
!   - 2026-12-11: Also available as `Vector_Product(vec, obj)`
!
! Returns:
!   Ans : [[Vector3D_]] - vector product `vec x obj`
!
! Examples
!
! - [test 3](|base|Vector3D/examples/Vector_Product_test_3.F90)
! - [test 5](|base|Vector3D/examples/Vector_Product_test_5.F90)
! - [test 6](|base|Vector3D/examples/Vector_Product_test_6.F90)
!
! See also: [[vector_product_2]]

INTERFACE
  MODULE PURE FUNCTION vector_product_3(vec, obj) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: vec(:)
    !! first vector, used as a 3D vector as described above
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! second vector
    TYPE(Vector3D_) :: Ans
    !! vector product
  END FUNCTION vector_product_3
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Vector_Product@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Vector triple product of three [[Vector3D_]] objects
!
! Returns the vector triple product of `u`, `v` and `w`.
! The result is a [[Vector3D_]].
!
! Returns:
!   Ans : [[Vector3D_]] - vector triple product
!
! Formula:
!   $$ Ans = \mathbf{u} \times (\mathbf{v} \times \mathbf{w})
!      = (\mathbf{u} \cdot \mathbf{w}) \mathbf{v}
!      - (\mathbf{u} \cdot \mathbf{v}) \mathbf{w} $$
!
! Examples
!
! - [test 4](|base|Vector3D/examples/Vector_Product_test_4.F90)
!
! See also: [[vector_product_1]], [[dot_product_4]]

INTERFACE
  MODULE PURE FUNCTION vector_product_4(u, v, w) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: u
    !! first vector
    CLASS(Vector3D_), INTENT(IN) :: v
    !! second vector
    CLASS(Vector3D_), INTENT(IN) :: w
    !! third vector
    TYPE(Vector3D_) :: Ans
    !! vector triple product
  END FUNCTION vector_product_4
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Vector_Product@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-24
! summary: Generic vector product for [[Vector3D_]]
!
! Computes a cross product or a vector triple product.
! It has four forms.
!
! 1. `Vector_Product(obj1, obj2)` with two [[Vector3D_]] objects
! 2. `Vector_Product(obj, Val)` with a [[Vector3D_]] and a real vector
! 3. `Vector_Product(vec, obj)` with a real vector and a [[Vector3D_]]
! 4. `Vector_Product(u, v, w)` with three [[Vector3D_]] objects
!
! The result is a [[Vector3D_]] in every form.
!
! Changes:
!   - 2026-12-11: Added the form with a real vector first
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Vector_Product_test_1.F90)
! - [test 2](|base|Vector3D/examples/Vector_Product_test_2.F90)
! - [test 4](|base|Vector3D/examples/Vector_Product_test_4.F90)
! - [test 6](|base|Vector3D/examples/Vector_Product_test_6.F90)
!
! See also: [[vector_product_1]], [[vector_product_2]],
! [[vector_product_3]], [[vector_product_4]]

INTERFACE Vector_Product
  MODULE PROCEDURE vector_product_1, vector_product_2, vector_product_3, &
    vector_product_4
END INTERFACE Vector_Product

PUBLIC :: Vector_Product

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Infix operator `.X.` for the vector product
!
! Writes the cross product of two vectors as `a .X. b`.
! At least one operand must be a [[Vector3D_]].
! The other operand is a [[Vector3D_]] or a real vector.
! The result is a [[Vector3D_]].
!
! Changes:
!   - 2026-12-11: Fixed the sign of `Val .X. obj` for a real vector `Val`
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Vector_Product_test_1.F90)
! - [test 2](|base|Vector3D/examples/Vector_Product_test_2.F90)
! - [test 3](|base|Vector3D/examples/Vector_Product_test_3.F90)
! - [test 5](|base|Vector3D/examples/Vector_Product_test_5.F90)
!
! See also: [[Vector_Product]]

INTERFACE OPERATOR(.X.)
  MODULE PROCEDURE vector_product_1, vector_product_2, vector_product_3
END INTERFACE OPERATOR(.X.)

PUBLIC :: OPERATOR(.X.)

!----------------------------------------------------------------------------
!                                                                 NORM2@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Euclidean length of a [[Vector3D_]]
!
! Returns the second norm, which is the length of `obj`.
!
! This function is available as `Norm2` and as `OPERATOR(.NORM.)`.
!
! Returns:
!   Ans : REAL(DFP) - length of `obj`
!
! Formula:
!   $$ Ans = \sqrt{\mathbf{obj} \cdot \mathbf{obj}} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Norm2_test_1.F90)
!
! See also: [[get_unitVector]]

INTERFACE
  MODULE PURE FUNCTION Norm2_obj(obj) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! input vector
    REAL(DFP) :: Ans
    !! length of `obj`
  END FUNCTION Norm2_obj
END INTERFACE

INTERFACE OPERATOR(.NORM.)
  MODULE PROCEDURE Norm2_obj
END INTERFACE OPERATOR(.NORM.)

PUBLIC :: OPERATOR(.NORM.)

INTERFACE Norm2
  MODULE PROCEDURE Norm2_obj
END INTERFACE Norm2

PUBLIC :: Norm2

!----------------------------------------------------------------------------
!                                                            UnitVector@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Unit vector in the direction of a [[Vector3D_]]
!
! Returns `obj` divided by its length.
! The result has length 1 and points the same way as `obj`.
!
! This function is available as `UnitVector`, `Hat` and `OPERATOR(.HAT.)`.
!
! @note
! `obj` must not be the zero vector.
! A debug build stops the program with `ERROR STOP` in this case.
! @endnote
!
! Changes:
!   - 2026-12-11: A debug build checks for a zero vector
!
! Returns:
!   Ans : [[Vector3D_]] - unit vector
!
! Formula:
!   $$ Ans = \frac{\mathbf{obj}}{\vert \mathbf{obj} \vert} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/UnitVector_test_1.F90)
!
! See also: [[Norm2_obj]]

INTERFACE
  MODULE PURE FUNCTION get_unitVector(obj) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: obj
    !! input vector
    TYPE(Vector3D_) :: Ans
    !! unit vector
  END FUNCTION get_unitVector
END INTERFACE

INTERFACE UnitVector
  MODULE PROCEDURE get_unitVector
END INTERFACE UnitVector

PUBLIC :: UnitVector

INTERFACE Hat
  MODULE PROCEDURE get_unitVector
END INTERFACE Hat

PUBLIC :: Hat

INTERFACE OPERATOR(.HAT.)
  MODULE PROCEDURE get_unitVector
END INTERFACE OPERATOR(.HAT.)

PUBLIC :: OPERATOR(.HAT.)

!----------------------------------------------------------------------------
!                                                                 Angle@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Angle between two [[Vector3D_]] objects
!
! Returns the angle between `u` and `v` in radians.
! The result lies between 0 and pi.
!
! This function is available as `Angle` and as `OPERATOR(.Angle.)`.
!
! @note
! Neither `u` nor `v` may be the zero vector.
! A debug build stops the program with `ERROR STOP` in this case.
! @endnote
!
! Changes:
!   - 2026-12-11: The result is accurate near 0 and pi and never `NaN`
!     for parallel vectors
!   - 2026-12-11: A debug build checks for a zero vector
!
! Returns:
!   Ans : REAL(DFP) - angle in radians
!
! Formula:
!   $$ \tan \theta = \frac{\vert \mathbf{u} \times \mathbf{v} \vert}
!      {\mathbf{u} \cdot \mathbf{v}} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Angle_test_1.F90)
! - [test 2](|base|Vector3D/examples/Angle_test_2.F90)
! - [test 3](|base|Vector3D/examples/Angle_test_3.F90)
!
! See also: [[Norm2_obj]]

INTERFACE
  MODULE PURE FUNCTION get_angle(u, v) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: u
    !! first vector
    CLASS(Vector3D_), INTENT(IN) :: v
    !! second vector
    REAL(DFP) :: Ans
    !! angle in radians
  END FUNCTION get_angle
END INTERFACE

INTERFACE OPERATOR(.Angle.)
  MODULE PROCEDURE get_angle
END INTERFACE OPERATOR(.Angle.)

PUBLIC :: OPERATOR(.Angle.)

INTERFACE Angle
  MODULE PROCEDURE get_angle
END INTERFACE Angle

PUBLIC :: Angle

!----------------------------------------------------------------------------
!                                                     ProjectionVector@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Vector projection of `u` onto `v`
!
! Returns the part of `u` that is parallel to `v`.
!
! This function is available as `ProjectionVector`,
! `OPERATOR(.ProjectionVector.)` and `OPERATOR(.Parallel.)`.
!
! @note
! `v` must not be the zero vector.
! A debug build stops the program with `ERROR STOP` in this case.
! @endnote
!
! Changes:
!   - 2026-12-11: A debug build checks for a zero vector
!
! Returns:
!   Ans : [[Vector3D_]] - vector projection of `u` onto `v`
!
! Formula:
!   $$ Ans = \frac{\mathbf{u} \cdot \mathbf{v}}
!      {\mathbf{v} \cdot \mathbf{v}} \mathbf{v} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/ProjectionVector_test_1.F90)
!
! See also: [[getNormal_Vector]], [[get_projection_obj]]

INTERFACE
  MODULE PURE FUNCTION get_projection_vector_obj(u, v) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: u
    !! vector to project
    CLASS(Vector3D_), INTENT(IN) :: v
    !! vector that gives the direction, must not be zero
    TYPE(Vector3D_) :: Ans
    !! vector projection
  END FUNCTION get_projection_vector_obj
END INTERFACE

INTERFACE ProjectionVector
  MODULE PROCEDURE get_projection_vector_obj
END INTERFACE ProjectionVector

PUBLIC :: ProjectionVector

INTERFACE OPERATOR(.ProjectionVector.)
  MODULE PROCEDURE get_projection_vector_obj
END INTERFACE OPERATOR(.ProjectionVector.)

PUBLIC :: OPERATOR(.ProjectionVector.)

INTERFACE OPERATOR(.Parallel.)
  MODULE PROCEDURE get_projection_vector_obj
END INTERFACE OPERATOR(.Parallel.)

PUBLIC :: OPERATOR(.Parallel.)

!----------------------------------------------------------------------------
!                                                                Normal@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Component of `u` normal to `v`
!
! Returns the part of `u` that is perpendicular to `v`.
! It is `u` minus its vector projection onto `v`.
!
! This function is available as `Normal` and as `OPERATOR(.Normal.)`.
!
! @note
! `v` must not be the zero vector.
! A debug build stops the program with `ERROR STOP` in this case.
! @endnote
!
! Changes:
!   - 2026-12-11: A debug build checks for a zero vector
!
! Returns:
!   Ans : [[Vector3D_]] - component of `u` normal to `v`
!
! Formula:
!   $$ Ans = \mathbf{u} - (\mathbf{u} \cdot \hat{\mathbf{v}})
!      \hat{\mathbf{v}} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Normal_test_1.F90)
!
! See also: [[get_projection_vector_obj]]

INTERFACE
  MODULE PURE FUNCTION getNormal_Vector(u, v) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: u
    !! vector to split
    CLASS(Vector3D_), INTENT(IN) :: v
    !! reference vector, must not be zero
    TYPE(Vector3D_) :: Ans
    !! component of `u` normal to `v`
  END FUNCTION getNormal_Vector
END INTERFACE

INTERFACE OPERATOR(.Normal.)
  MODULE PROCEDURE getNormal_Vector
END INTERFACE OPERATOR(.Normal.)

PUBLIC :: OPERATOR(.Normal.)

INTERFACE Normal
  MODULE PROCEDURE getNormal_Vector
END INTERFACE Normal

PUBLIC :: Normal

!----------------------------------------------------------------------------
!                                                           Projection@Misc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Scalar projection of `u` onto `v`
!
! Returns the signed length of the projection of `u` onto the direction
! of `v`.
!
! The result is negative when the angle between `u` and `v` is
! larger than 90 degrees.
!
! This function is available as `Projection` and as `OPERATOR(.Projection.)`.
!
! @note
! `v` must not be the zero vector.
! A debug build stops the program with `ERROR STOP` in this case.
! @endnote
!
! Changes:
!   - 2026-12-11: A debug build checks for a zero vector
!
! Returns:
!   Ans : REAL(DFP) - scalar projection of `u` onto `v`
!
! Formula:
!   $$ Ans = \mathbf{u} \cdot \hat{\mathbf{v}} $$
!
! Examples
!
! - [test 1](|base|Vector3D/examples/Projection_test_1.F90)
!
! See also: [[get_projection_vector_obj]]

INTERFACE
  MODULE PURE FUNCTION get_projection_obj(u, v) RESULT(Ans)
    CLASS(Vector3D_), INTENT(IN) :: u
    !! vector to project
    CLASS(Vector3D_), INTENT(IN) :: v
    !! vector that gives the direction, must not be zero
    REAL(DFP) :: Ans
    !! scalar projection
  END FUNCTION get_projection_obj
END INTERFACE

INTERFACE Projection
  MODULE PROCEDURE get_projection_obj
END INTERFACE Projection

PUBLIC :: Projection

INTERFACE OPERATOR(.Projection.)
  MODULE PROCEDURE get_projection_obj
END INTERFACE OPERATOR(.Projection.)

PUBLIC :: OPERATOR(.Projection.)

END MODULE Vector3D_Method

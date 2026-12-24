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

!> author: Vikas Sharma, Ph. D.
! date: 1 March 2021
! summary: This module contains the methods for QuadraturePoint

MODULE QuadraturePoint_Method
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: DFP, I4B, LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: Set
PUBLIC :: Initiate
PUBLIC :: InitiateFacetQuadrature
PUBLIC :: Copy
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: QuadraturePoint
PUBLIC :: QuadraturePoint_Pointer
PUBLIC :: DEALLOCATE
PUBLIC :: SIZE
PUBLIC :: GetTotalQuadraturePoints
PUBLIC :: GetXiDimension
PUBLIC :: GetQuadraturePoints
PUBLIC :: GetQuadraturePoints_
PUBLIC :: GetQuadratureWeights_
PUBLIC :: GetPoints
PUBLIC :: Outerprod
PUBLIC :: Display
! PUBLIC :: QuadraturePoint_MdEncode
PUBLIC :: QuadraturePointIdToName
PUBLIC :: QuadraturePoint_ToChar
PUBLIC :: QuadraturePoint_ToInteger
PUBLIC :: QuadraturePointNameToId
PUBLIC :: MdEncode

!----------------------------------------------------------------------------
!                                 QuadratuePointNameToId@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-06
! summary:  Quadrature point name to quadrature point id
!
! Returns the integer id of a quadrature type, given its name.
! The name is not case sensitive. For example, `"GaussLegendre"` and
! `"GAUSSLEGENDRE"` give the same id.
!
! This function is also available under the generic name
! `QuadraturePoint_ToInteger`.
!
! @note
! An unknown name gives the id `-1`.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - id of the quadrature type
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/QuadraturePointNameToId_test_1.F90)
!
! See also: [[QuadraturePointIdToName]], [[QuadraturePoint_ToChar]]

INTERFACE QuadraturePoint_ToInteger
  MODULE FUNCTION QuadraturePointNameToId(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the quadrature type, for example `"GaussLegendre"`
    INTEGER(I4B) :: ans
    !! id of the quadrature type, `-1` if the name is unknown
  END FUNCTION QuadraturePointNameToId
END INTERFACE QuadraturePoint_ToInteger

!----------------------------------------------------------------------------
!                                 QuadratuePointIdToName@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-06
! summary: Convert Quadrature point from int id to string name
!
! Returns the name of a quadrature type as a `String`, given its id.
! The name is in mixed case, such as `"GaussLegendre"`.
! If `isUpper` is true, the name is in upper case.
!
! Changes:
!   - 2026-12-11: The routine now respects `isUpper`
!
! Returns:
!   ans : TYPE(String) - name of the quadrature type
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/QuadraturePoint_ToChar_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/QuadraturePoint_ToChar_test_2.F90)
!   in upper case
!
! See also: [[QuadraturePointNameToId]], [[QuadraturePoint_ToChar]]

INTERFACE
  MODULE FUNCTION QuadraturePointIdToName(name, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: name
    !! id of the quadrature type
    TYPE(String) :: ans
    !! name of the quadrature type
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, the name is in upper case; default is `.FALSE.`
  END FUNCTION QuadraturePointIdToName
END INTERFACE

!----------------------------------------------------------------------------
!                                  QuadraturePoint_ToChar@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-18
! summary:  Convert Quadrature point from int id to char name
!
! Returns the name of a quadrature type as a character string, given
! its id. The name is in mixed case, such as `"GaussLegendre"`.
! If `isUpper` is true, the name is in upper case.
!
! Changes:
!   - 2026-12-11: The routine now respects `isUpper`
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the quadrature type
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/QuadraturePoint_ToChar_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/QuadraturePoint_ToChar_test_2.F90)
!   in upper case
!
! See also: [[QuadraturePointNameToId]], [[QuadraturePointIdToName]]

INTERFACE
  MODULE FUNCTION QuadraturePoint_ToChar(name, isUpper) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: name
    !! id of the quadrature type
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isUpper
    !! if true, the name is in upper case; default is `.FALSE.`
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the quadrature type
  END FUNCTION QuadraturePoint_ToChar
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Copy@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Copies a quadrature point object into another one
!
! Copies `obj2` into `obj`. The copy includes the sizes and the array
! `points`.
!
! If `obj2%points` is not allocated, the routine deallocates `obj%points`.
!
! This routine is available as `Initiate`, `Copy` and as the assignment
! `obj = obj2`.
!
! Changes:
!   - 2026-12-11: A copy of an empty object deallocates `obj%points`
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Copy_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/Copy_test_2.F90)
!   copy of an empty object
!
! See also: [[obj_Initiate1]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Copy(obj, obj2)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! the copy
    TYPE(QuadraturePoint_), INTENT(IN) :: obj2
    !! the object to copy
  END SUBROUTINE obj_Copy
END INTERFACE Initiate

INTERFACE Copy
  MODULE PROCEDURE obj_Copy
END INTERFACE Copy

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Copy
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Initiates the quadrature points from an array of points
!
! Stores the given points and weights in `obj`.
! It sets `obj%nrow` and `obj%ncol` to the shape of `points`, and
! `obj%txi` to `obj%nrow - 1`.
!
! The array `obj%points` can be larger, because the routine keeps the
! memory of `obj` when the new points fit in it.
!
! Changes:
!   - 2026-12-24: Sets `nrow` and `ncol`, and allocates only to grow
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate1(obj, points)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(IN) :: points(:, :)
    !! quadrature points and weights.
    !! `points(:, ipoint)` holds the data of point `ipoint`.
    !! The last row is the weight.
    !! The other rows are the coordinates.
  END SUBROUTINE obj_Initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Allocates space for a given number of quadrature points
!
! Sets `obj%txi`, sets `obj%nrow` to `txi + 1` and `obj%ncol` to `tpoints`.
! All points and weights are zero.
!
! The array `obj%points` can be larger, because the routine keeps the
! memory of `obj` when the new points fit in it.
!
! Changes:
!   - 2026-12-24: Sets `nrow` and `ncol`, and allocates only to grow
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate1]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate2(obj, txi, tpoints)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: txi
    !! dimension of the reference element: 1 for a line, 2 for a 2D
    !! element and 3 for a 3D element
    INTEGER(I4B), INTENT(IN) :: tpoints
    !! total number of quadrature points
  END SUBROUTINE obj_Initiate2
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Initiates the quadrature points of a reference element,
!   with the quadrature type given by name
!
! Computes the quadrature points of `refElem` that integrate a
! polynomial of the given `order` exactly.
! You give the quadrature type by its name.
! The routine converts the name to an id and calls [[obj_Initiate5]].
!
! Examples
!
! - [test 4](|base|QuadraturePoint/examples/Initiate_test_4.F90)
! - [test 7](|base|QuadraturePoint/examples/Initiate_test_7.F90)
!
! An unknown `quadratureType` prints an error. Then a debug build stops,
! and a release build leaves `obj` empty.
!
! Changes:
!   - 2026-12-25: A debug build stops for an unknown `quadratureType`
!   - 2026-12-12: An unknown `quadratureType` leaves `obj` empty.
!     Before, the id `-1` was passed on (easifem/base#361).
!
! See also: [[obj_Initiate5]], [[QuadraturePointNameToId]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate3(obj, refElem, order, quadratureType, &
                                  alpha, beta, lambda)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    CLASS(ReferenceElement_), INTENT(IN) :: refElem
    !! reference element
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    CHARACTER(*), INTENT(IN) :: quadratureType
    !! name of the quadrature type, for example `"GaussLegendre"`,
    !! `"GaussLegendreLobatto"`, `"GaussLegendreRadauLeft"`,
    !! `"GaussChebyshev"` or `"GaussChebyshevRadauRight"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE obj_Initiate3
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Initiates the quadrature points of a reference element
!   from the number of points, with the quadrature type given by name
!
! Computes the quadrature points of `refElem` from the number of points
! `nips`. You give the quadrature type by its name.
! The routine converts the name to an id. Then it calls the `Initiate`
! routine that takes `nips` and an integer quadrature type.
!
! Examples
!
! - [test 4](|base|QuadraturePoint/examples/Initiate_test_4.F90)
! - [test 7](|base|QuadraturePoint/examples/Initiate_test_7.F90)
!
! An unknown `quadratureType` prints an error. Then a debug build stops,
! and a release build leaves `obj` empty.
!
! Changes:
!   - 2026-12-25: A debug build stops for an unknown `quadratureType`
!   - 2026-12-12: An unknown `quadratureType` leaves `obj` empty.
!     Before, the id `-1` was passed on (easifem/base#361).
!
! See also: [[obj_Initiate3]], [[QuadraturePointNameToId]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate4(obj, refElem, nips, quadratureType, &
                                  alpha, beta, lambda)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    CLASS(ReferenceElement_), INTENT(IN) :: refElem
    !! reference element
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of quadrature points in each direction
    CHARACTER(*), INTENT(IN) :: quadratureType
    !! name of the quadrature type, for example `"GaussLegendre"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE obj_Initiate4
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Constructs the quadrature points of a reference element
!
! Computes the quadrature points of `refElem` that integrate a
! polynomial of the given `order` exactly.
! The same `order` and the same quadrature type apply to every
! direction.
!
! The domain and the nodal coordinates come from `refElem`.
!
! Examples
!
! - [test 4](|base|QuadraturePoint/examples/Initiate_test_4.F90)
!
! See also: [[obj_Initiate3]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate5(obj, refElem, order, quadratureType, &
                                  alpha, beta, lambda)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    CLASS(ReferenceElement_), INTENT(IN) :: refElem
    !! reference element
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! id of the quadrature type, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft` or
    !! `GaussChebyshev`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE obj_Initiate5
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Initiates the quadrature points of a reference element
!   from the number of points
!
! Computes the quadrature points of `refElem` from the number of points
! `nips`.
! The same `nips`, the same quadrature type and the same parameters
! apply to every direction.
!
! The element type, the domain and the nodal coordinates come from
! `refElem`. The routine then calls [[obj_Initiate10]].
!
! Examples
!
! - [test 4](|base|QuadraturePoint/examples/Initiate_test_4.F90)
!   quadrangle with `nips`
!
! See also: [[obj_Initiate10]], [[obj_Initiate5]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate6(obj, refElem, nips, quadratureType, &
                                  alpha, beta, lambda)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    CLASS(ReferenceElement_), INTENT(IN) :: refElem
    !! reference element
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of integration points in each direction
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! id of the quadrature type, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft` or
    !! `GaussChebyshev`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE obj_Initiate6
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Initiates the quadrature points of a reference element
!   from the order of the integrand in each direction
!
! Computes the quadrature points of `refElem` for the orders `p`, `q`
! and `r` in the x, y and z directions.
! Each direction has its own quadrature type and its own Jacobi and
! ultraspherical parameters.
!
! The element type, the domain and the nodal coordinates come from
! `refElem`. The routine then calls [[obj_Initiate11]].
!
! Changes:
!   - 2026-12-11: Added the missing implementation
!
! Examples
!
! - [test 5](|base|QuadraturePoint/examples/Initiate_test_5.F90)
!   quadrangle and hexahedron with different orders per direction
! - [test 8](|base|QuadraturePoint/examples/Initiate_test_8.F90)
!   prism
!
! See also: [[obj_Initiate11]], [[obj_Initiate8]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate7(obj, refElem, p, q, r, quadratureType1, &
                                  quadratureType2, quadratureType3, &
                                  alpha1, beta1, lambda1, &
                                  alpha2, beta2, lambda2, &
                                  alpha3, beta3, lambda3)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    CLASS(ReferenceElement_), INTENT(IN) :: refElem
    !! reference element
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the integrand in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the integrand in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! id of the quadrature type in the x direction, for example
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussLegendreRadauLeft`
    !! or `GaussChebyshev`
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! id of the quadrature type in the y direction
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! id of the quadrature type in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and ultraspherical parameters in the z direction
  END SUBROUTINE obj_Initiate7
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Initiates the quadrature points of a reference element
!   from the number of points in each direction
!
! Computes the quadrature points of `refElem` with `nipsx`, `nipsy`
! and `nipsz` points in the x, y and z directions.
! Each direction has its own quadrature type and its own Jacobi and
! ultraspherical parameters.
!
! The element type, the domain and the nodal coordinates come from
! `refElem`. The routine then calls [[obj_Initiate12]].
!
! Examples
!
! - [test 4](|base|QuadraturePoint/examples/Initiate_test_4.F90)
!   quadrangle with 2 points in x and 3 points in y
!
! See also: [[obj_Initiate12]], [[obj_Initiate6]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate8(obj, refElem, nipsx, nipsy, nipsz, &
                                  quadratureType1, quadratureType2, &
                                  quadratureType3, alpha1, beta1, lambda1, &
                                  alpha2, beta2, lambda2, &
                                  alpha3, beta3, lambda3)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    CLASS(ReferenceElement_), INTENT(IN) :: refElem
    !! reference element
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of integration points in the x direction
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of integration points in the y direction
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of integration points in the z direction
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! id of the quadrature type in the x direction, for example
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussLegendreRadauLeft`
    !! or `GaussChebyshev`
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! id of the quadrature type in the y direction
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! id of the quadrature type in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and ultraspherical parameters in the z direction
  END SUBROUTINE obj_Initiate8
END INTERFACE Initiate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Initiates the quadrature points from an element type and the
!   order of the integrand
!
! Computes the quadrature points of an element from its type
! `elemType` and its domain `domainName`.
! You do not need a reference element object.
!
! The same `order`, the same quadrature type and the same parameters
! apply to every direction.
!
! This routine calls [[obj_Initiate11]].
!
! Examples
!
! - [test 2](|base|QuadraturePoint/examples/Initiate_test_2.F90)
!   line, triangle, quadrangle and hexahedron
! - [test 6](|base|QuadraturePoint/examples/Initiate_test_6.F90)
!   unit and biunit line
!
! See also: [[obj_Initiate5]], [[obj_Initiate10]], [[obj_Initiate11]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate9(obj, elemType, domainName, order, &
                                  quadratureType, alpha, beta, lambda, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! id of the quadrature type, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft` or
    !! `GaussChebyshev`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the element, `xij(:, inode)` is node `inode`
  END SUBROUTINE obj_Initiate9
END INTERFACE Initiate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Initiates the quadrature points from an element type and the
!   number of points
!
! Computes the quadrature points of an element from its type
! `elemType` and its domain `domainName`.
! You do not need a reference element object.
!
! The same `nips`, the same quadrature type and the same parameters
! apply to every direction.
! For a quadrangle, `nips(1)` is the number of points along each
! direction. The total number of points is then `nips(1) * nips(1)`.
! For a prism, `nips(1)` is both the number of points of the triangle and
! the number of points in the z direction.
!
! This routine calls [[obj_Initiate12]].
!
! Examples
!
! - [test 2](|base|QuadraturePoint/examples/Initiate_test_2.F90)
!   quadrangle with `nips`
! - [test 6](|base|QuadraturePoint/examples/Initiate_test_6.F90)
!   unit and biunit line
!
! See also: [[obj_Initiate9]], [[obj_Initiate12]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate10(obj, elemType, domainName, nips, &
                                   quadratureType, alpha, beta, lambda, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of integration points in each direction
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! id of the quadrature type, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft` or
    !! `GaussChebyshev`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the element, `xij(:, inode)` is node `inode`
  END SUBROUTINE obj_Initiate10
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Initiates the quadrature points from an element type and the
!   order of the integrand in each direction
!
! Computes the quadrature points of an element from its type
! `elemType` and its domain `domainName`.
! You do not need a reference element object.
!
! The orders of the integrand in the three directions are `p`, `q`
! and `r`. Each direction has its own quadrature type and its own
! Jacobi and ultraspherical parameters. For each direction, the routine
! finds the number of points that integrate the given order exactly.
!
! The routine uses the direction data that the element topology needs.
!
! 1. Line, triangle and tetrahedron use `p` and `quadratureType1`.
! 2. Quadrangle uses `p`, `q` and the types 1 and 2.
! 3. Hexahedron uses all three directions.
! 4. Prism uses `p`, type 1 for the triangle, and `r`, type 3 for z.
!    The Jacobi and ultraspherical parameters of z apply to z only.
! 5. Pyramid uses `p`, `q`, the types 1 and 2 for the base, and `r` for z.
!    In z it always uses a Gauss-Jacobi rule, so type 3 is not used.
!    See [[QuadraturePoint_Pyramid3_]].
!
! For a line, `domainName` matters only when `xij` is absent.
! The points are then on [0, 1] for `"UNIT"` and on [-1, 1] otherwise.
!
! The value of `obj%txi` is `MAX(SIZE(xij, 1), nsd)`, where `nsd` is the
! dimension of the element. If `xij` is absent, it is `nsd`.
! The value of `obj%nrow` is `obj%txi + 1`, and `obj%ncol` is the total
! number of points. The data is in `obj%points(1:obj%nrow, 1:obj%ncol)`.
! The array can be larger, because the routine keeps the memory of `obj`
! when the new points fit in it.
!
! Changes:
!   - 2026-12-24: Sets `nrow` and `ncol`, and allocates only to grow
!   - 2026-12-11: A line now respects `domainName`
!   - 2026-12-11: Unsupported topologies now give an empty object
!   - 2026-12-15: Supports prism
!   - 2026-12-23: Supports pyramid
!   - 2026-12-15: Triangle and tetrahedron work for all orders. Before,
!     order 0 and orders above 20 failed for a triangle, and orders above
!     21 failed for a tetrahedron.
!
! Examples
!
! - [test 3](|base|QuadraturePoint/examples/Initiate_test_3.F90)
!   quadrangle and hexahedron with different orders per direction
! - [test 8](|base|QuadraturePoint/examples/Initiate_test_8.F90)
!   prism
! - [test 10](|base|QuadraturePoint/examples/Initiate_test_10.F90)
!   pyramid
! - [test 9](|base|QuadraturePoint/examples/Initiate_test_9.F90)
!   triangle and tetrahedron of low and high orders
!
! See also: [[obj_Initiate7]], [[obj_Initiate9]], [[obj_Initiate12]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate11(obj, elemType, domainName, p, q, r, &
                                   quadratureType1, quadratureType2, &
                                   quadratureType3, alpha1, beta1, lambda1, &
                                   alpha2, beta2, lambda2, &
                                   alpha3, beta3, lambda3, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: elemtype
    !! element type, for example `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the integrand in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the integrand in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! id of the quadrature type in the x direction, for example
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussLegendreRadauLeft`
    !! or `GaussChebyshev`
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! id of the quadrature type in the y direction
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! id of the quadrature type in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and ultraspherical parameters in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the element, `xij(:, inode)` is node `inode`
  END SUBROUTINE obj_Initiate11
END INTERFACE Initiate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Initiates the quadrature points from an element type and the
!   number of points in each direction
!
! Computes the quadrature points of an element from its type
! `elemType` and its domain `domainName`.
! You do not need a reference element object.
!
! The numbers of points in the three directions are `nipsx`, `nipsy`
! and `nipsz`. Each direction has its own quadrature type and its own
! Jacobi and ultraspherical parameters.
!
! The routine uses the direction data that the element topology needs.
!
! 1. Line, triangle and tetrahedron use `nipsx` and `quadratureType1`.
!    If the tetrahedron has no rule with `nipsx` points, for example 7,
!    the routine prints an error and `obj` is empty.
! 2. Quadrangle uses `nipsx`, `nipsy` and the types 1 and 2.
! 3. Hexahedron uses all three directions.
! 4. Prism uses `nipsx`, type 1 for the triangle, and `nipsz`, type 3
!    for z. Here `nipsx` is the total number of triangle points.
!    If the triangle has no rule with `nipsx` points, for example 5,
!    the routine prints an error and `obj` is empty.
! 5. Pyramid uses `nipsx`, `nipsy`, the types 1 and 2 for the base, and
!    `nipsz` for z. Type 3 is not used.
!    See [[QuadraturePoint_Pyramid4_]].
!
! For a line, `domainName` matters only when `xij` is absent.
! The points are then on [0, 1] for `"UNIT"` and on [-1, 1] otherwise.
!
! The value of `obj%txi` is `MAX(SIZE(xij, 1), nsd)`, where `nsd` is the
! dimension of the element. If `xij` is absent, it is `nsd`.
! The value of `obj%nrow` is `obj%txi + 1`, and `obj%ncol` is the total
! number of points. The data is in `obj%points(1:obj%nrow, 1:obj%ncol)`.
! The array can be larger, because the routine keeps the memory of `obj`
! when the new points fit in it.
!
! Changes:
!   - 2026-12-25: A tetrahedron without a rule for `nipsx` points gives
!     an empty object. Before, all points and weights were zero.
!   - 2026-12-24: Sets `nrow` and `ncol`, and allocates only to grow
!   - 2026-12-11: A line now respects `domainName`
!   - 2026-12-11: Unsupported topologies now give an empty object
!   - 2026-12-15: Supports prism
!   - 2026-12-23: Supports pyramid
!
! Examples
!
! - [test 3](|base|QuadraturePoint/examples/Initiate_test_3.F90)
!   quadrangle and hexahedron with different `nips` per direction
! - [test 8](|base|QuadraturePoint/examples/Initiate_test_8.F90)
!   prism
! - [test 10](|base|QuadraturePoint/examples/Initiate_test_10.F90)
!   pyramid
! - [test 11](|base|QuadraturePoint/examples/Initiate_test_11.F90)
!   tetrahedron and prism without a rule for the number of points
!
! See also: [[obj_Initiate8]], [[obj_Initiate10]], [[obj_Initiate11]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate12(obj, elemType, domainName, nipsx, nipsy, &
                                   nipsz, quadratureType1, quadratureType2, &
                                   quadratureType3, alpha1, beta1, lambda1, &
                                   alpha2, beta2, lambda2, &
                                   alpha3, beta3, lambda3, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of integration points in the x direction
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of integration points in the y direction
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of integration points in the z direction
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! id of the quadrature type in the x direction, for example
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussLegendreRadauLeft`
    !! or `GaussChebyshev`
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! id of the quadrature type in the y direction
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! id of the quadrature type in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and ultraspherical parameters in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the element, `xij(:, inode)` is node `inode`
  END SUBROUTINE obj_Initiate12
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                       QuadraturePoint@ConstructureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns a new quadrature point object built from an array
!
! Returns a `QuadraturePoint_` object that holds a copy of `points`.
! Its `txi` is `SIZE(points, 1) - 1`.
!
! Returns:
!   obj : `TYPE(QuadraturePoint_)` - the new object
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/QuadraturePoint_test_1.F90)
!
! See also: [[quad_Constructor_1]], [[obj_Initiate1]]

INTERFACE QuadraturePoint
  MODULE PURE FUNCTION quad_Constructor1(points) RESULT(obj)
    TYPE(QuadraturePoint_) :: obj
    !! the new quadrature point object
    REAL(DFP), INTENT(IN) :: points(:, :)
    !! quadrature points and weights.
    !! `points(:, ipoint)` holds the data of point `ipoint`.
    !! The last row is the weight.
    !! The other rows are the coordinates.
  END FUNCTION quad_Constructor1
END INTERFACE QuadraturePoint

!----------------------------------------------------------------------------
!                                 QuadraturePoint_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns a pointer to a newly created instance of quadrature points
!
! Allocates a new `QuadraturePoint_` object and returns a pointer to it.
! The object holds a copy of `points`.
! Its `txi` is `SIZE(points, 1) - 1`.
!
! @note
! The caller owns the pointer. Deallocate it when it is no longer needed.
! @endnote
!
! Returns:
!   obj : `TYPE(QuadraturePoint_), POINTER` - the new object
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/QuadraturePoint_test_1.F90)
!
! See also: [[quad_Constructor1]]

INTERFACE QuadraturePoint_Pointer
  MODULE PURE FUNCTION quad_Constructor_1(points) RESULT(obj)
    TYPE(QuadraturePoint_), POINTER :: obj
    !! pointer to the new quadrature point object
    REAL(DFP), INTENT(IN) :: points(:, :)
    !! quadrature points and weights.
    !! `points(:, ipoint)` holds the data of point `ipoint`.
    !! The last row is the weight.
    !! The other rows are the coordinates.
  END FUNCTION quad_Constructor_1
END INTERFACE QuadraturePoint_Pointer

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Deallocates the data stored inside the quadrature point
!
! Deallocates `obj%points` when it holds data.
! Then it sets `obj%txi` to 0, as in a new object.
! It is safe to call this routine on an empty object.
!
! Changes:
!   - 2026-12-11: Sets `obj%txi` to 0 instead of -1
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate1]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE quad_Deallocate(obj)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
  END SUBROUTINE quad_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                           SIZE@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns the size of the quadrature data along one dimension
!
! Dimension 1 is the number of rows, `obj%nrow`, which is `obj%txi + 1`.
! Dimension 2 is the number of quadrature points, `obj%ncol`.
! Both are 0 for an empty object.
!
! @note
! The array `obj%points` can be larger than this. Use this function, and not
! `SIZE(obj%points, 2)`, to get the number of points.
! @endnote
!
! Changes:
!   - 2026-12-25: Returns the size of the data, not of the array
!
! Returns:
!   ans : `INTEGER(I4B)` - size of the data along `dims`
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Size_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/Size_test_2.F90)
!   with a reused object
!
! See also: [[obj_GetTotalQuadraturePoints1]]

INTERFACE SIZE
  MODULE PURE FUNCTION obj_Size(obj, dims) RESULT(ans)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: dims
    !! 1 for rows, 2 for quadrature points
    INTEGER(I4B) :: ans
    !! size of the data along `dims`
  END FUNCTION obj_Size
END INTERFACE SIZE

!----------------------------------------------------------------------------
!                                       getTotalQuadraturepoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns the number of quadrature points stored in an object
!
! Returns the number of quadrature points in `obj`, which is `obj%ncol`.
! It is 0 for an empty object.
! The array `obj%points` can have more columns than this.
!
! Returns:
!   ans : `INTEGER(I4B)` - number of quadrature points
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetTotalQuadraturePoints_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/Size_test_2.F90)
!   with a reused object
!
! See also: [[obj_GetTotalQuadraturePoints2]], [[obj_Size]]

INTERFACE GetTotalQuadraturepoints
  MODULE PURE FUNCTION obj_GetTotalQuadraturePoints1(obj) RESULT(ans)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    INTEGER(I4B) :: ans
    !! number of quadrature points
  END FUNCTION obj_GetTotalQuadraturePoints1
END INTERFACE GetTotalQuadraturepoints

!----------------------------------------------------------------------------
!                                       GetTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns the number of quadrature points of an element
!
! Returns how many quadrature points a rule of the given orders and
! types has on the element `elemType`.
! The routine does not need an object.
!
! The element shape decides which arguments the routine reads.
!
! - Line, triangle and tetrahedron use `p` and `quadratureType1`.
! - Quadrangle uses `p`, `q`, `quadratureType1` and `quadratureType2`.
!   The result is the product of the point counts in the two directions.
! - Hexahedron uses `p`, `q`, `r` and all three quadrature types.
!   The result is the product of the point counts in the three
!   directions.
! - Prism uses `p` and `quadratureType1` for the triangle, and `r` and
!   `quadratureType3` for the z direction.
!   The result is the product of the two point counts.
! - Pyramid uses `p`, `q`, `r`, `quadratureType1` and `quadratureType2`.
!   The result is the product of the point counts in the three
!   directions.
!
! @note
! A point has no quadrature rule. A debug build prints an error and stops,
! and a release build returns 0.
! @endnote
!
! Changes:
!   - 2026-12-25: A debug build stops for unsupported elements
!   - 2026-12-11: Returns 0 for unsupported elements
!   - 2026-12-15: Supports prism
!   - 2026-12-23: Supports pyramid
!
! Returns:
!   ans : `INTEGER(I4B)` - number of quadrature points
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetTotalQuadraturePoints_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/GetTotalQuadraturePoints_test_2.F90)
!   with a prism, a pyramid and a point
!
! See also: [[obj_GetTotalQuadraturePoints1]]

INTERFACE GetTotalQuadraturePoints
  MODULE FUNCTION obj_GetTotalQuadraturePoints2(elemType, p, q, r, &
                                                quadratureType1, &
                                                quadratureType2, &
                                                quadratureType3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemtype
    !! element type, for example `Line2` or `Quadrangle4`
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the integrand in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the integrand in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! quadrature type in the x direction, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft`,
    !! `GaussLegendreRadauRight` or a `GaussChebyshev` type
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! quadrature type in the y direction
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! quadrature type in the z direction
    INTEGER(I4B) :: ans
    !! number of quadrature points
  END FUNCTION obj_GetTotalQuadraturePoints2
END INTERFACE GetTotalQuadraturePoints

!----------------------------------------------------------------------------
!                                              GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns the coordinates and weight of one quadrature point
!
! Returns the coordinates and the weight of quadrature point `num`.
! The routine first sets `points` to zero.
! Then it writes the first `obj%txi` coordinates.
! If `num` is larger than the number of points, the coordinates and the
! weight are zero.
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetQuadraturePoints_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/GetQuadraturePoints_test_2.F90)
!   with a reused object
!
! See also: [[obj_GetQuadraturePoints2]], [[obj_GetQuadraturePoints_1]]

INTERFACE GetQuadraturePoints
  MODULE PURE SUBROUTINE obj_GetQuadraturePoints1(obj, points, weights, num)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(INOUT) :: points(3)
    !! coordinates `[xi, eta, zeta]` of the point
    REAL(DFP), INTENT(INOUT) :: weights
    !! weight of the point
    INTEGER(I4B), INTENT(IN) :: num
    !! index of the quadrature point, from 1 to the number of points
  END SUBROUTINE obj_GetQuadraturePoints1
END INTERFACE GetQuadraturePoints

!----------------------------------------------------------------------------
!                                              GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Returns the coordinates and weights of all quadrature points
!
! Returns the coordinates and the weights of all quadrature points.
! The routine allocates `points` with shape `(3, n)`.
! Here `n` is the number of quadrature points.
! It allocates `weights` with size `n`.
! Only the first `obj%txi` rows of `points` hold coordinates.
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetQuadraturePoints_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/GetQuadraturePoints_test_2.F90)
!   with a reused object
!
! See also: [[obj_GetQuadraturePoints1]], [[obj_GetQuadraturePoints_1]]

INTERFACE GetQuadraturePoints
  MODULE PURE SUBROUTINE obj_GetQuadraturePoints2(obj, points, weights)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: points(:, :)
    !! `points(:, j)` is `[xi, eta, zeta]` of the jth quadrature point
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: weights(:)
    !! `weights(j)` is the weight of the jth quadrature point
  END SUBROUTINE obj_GetQuadraturePoints2
END INTERFACE GetQuadraturePoints

!----------------------------------------------------------------------------
!                                              GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-07
! summary: Writes all quadrature points and weights into given arrays
!
! Writes the coordinates and the weights of all quadrature points into
! `points` and `weights`.
! It does not allocate them.
! It returns the number of rows and columns written in `nrow` and `ncol`.
!
! @note
! `points` must have at least 3 rows and `ncol` columns.
! `weights` must have at least `ncol` entries.
! @endnote
!
! The first `obj%txi` rows of `points` hold the coordinates.
! The routine sets the remaining rows, up to row 3, to zero.
! It sets `nrow` to 3.
!
! Changes:
!   - 2026-12-11: Sets the unused rows of `points` to zero
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetQuadraturePoints__test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/GetQuadraturePoints__test_2.F90)
!   with points in 1D
! - [test 4](|base|QuadraturePoint/examples/GetQuadraturePoints_test_2.F90)
!   with a reused object
!
! See also: [[obj_GetQuadraturePoints_2]], [[obj_GetQuadraturePoints2]],
! [[obj_GetQuadratureWeights1_]]

INTERFACE GetQuadraturePoints_
  MODULE PURE SUBROUTINE obj_GetQuadraturePoints_1(obj, points, weights, &
                                                   nrow, ncol)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(INOUT) :: points(:, :)
    !! `points(:, j)` is `[xi, eta, zeta]` of the jth quadrature point
    REAL(DFP), INTENT(INOUT) :: weights(:)
    !! `weights(j)` is the weight of the jth quadrature point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `points`.
    !! `nrow` is always 3.
    !! `ncol` is the number of quadrature points.
    !! It is also the number of entries written in `weights`.
  END SUBROUTINE obj_GetQuadraturePoints_1
END INTERFACE GetQuadraturePoints_

!----------------------------------------------------------------------------
!                                              GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Writes the coordinates of all points into a given array
!
! Writes the coordinates of all quadrature points into `points`, without the
! weights. It does not allocate `points`.
! It returns the number of rows and columns written in `nrow` and `ncol`.
!
! It writes only the first `GetXiDimension(obj)` rows. The version with
! weights, [[obj_GetQuadraturePoints_1]], always writes 3 rows.
! The other entries of `points` do not change.
!
! @note
! `points` must have at least `nrow` rows and `ncol` columns.
! @endnote
!
!```fortran
! CALL GetQuadraturePoints_(obj=quad, points=xij, nrow=nrow, ncol=ncol)
!```
!
! Examples
!
! - [test 3](|base|QuadraturePoint/examples/GetQuadraturePoints__test_3.F90)
!
! See also: [[obj_GetPoints1]], [[obj_GetQuadratureWeights1_]]

INTERFACE GetQuadraturePoints_
  MODULE PURE SUBROUTINE obj_GetQuadraturePoints_2(obj, points, nrow, ncol)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(INOUT) :: points(:, :)
    !! `points(:, j)` holds the coordinates of the jth quadrature point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `points`.
    !! `nrow` is the number of coordinates of a point.
    !! `ncol` is the number of quadrature points.
  END SUBROUTINE obj_GetQuadraturePoints_2
END INTERFACE GetQuadraturePoints_

!----------------------------------------------------------------------------
!                                              GetQuadratureWeight@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-07
! summary: Writes the quadrature weights into a given array
!
! Writes the weights of all quadrature points into `weights`.
! It does not allocate `weights`.
! It returns the number of weights written in `tsize`.
!
! @note
! `weights` must have at least as many entries as there are quadrature
! points.
! @endnote
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetQuadratureWeights__test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/GetQuadraturePoints_test_2.F90)
!   with a reused object
!
! See also: [[obj_GetQuadraturePoints_1]]

INTERFACE GetQuadratureWeights_
  MODULE PURE SUBROUTINE obj_GetQuadratureWeights1_(obj, weights, tsize)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(INOUT) :: weights(:)
    !! `weights(j)` is the weight of the jth quadrature point
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `weights`
  END SUBROUTINE obj_GetQuadratureWeights1_
END INTERFACE GetQuadratureWeights_

!----------------------------------------------------------------------------
!                                                  GetXiDimension@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Returns the number of coordinates of a quadrature point
!
! Returns the number of coordinates of each point in `obj`. It is 1 for a
! line, 2 for a triangle, and 3 for a tetrahedron. It is 0 if `obj` is empty.
!
! Use this function instead of `obj%txi`.
!
! Returns:
!   ans : `INTEGER(I4B)` - number of coordinates of a point
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetXiDimension_test_1.F90)
!
! See also: [[obj_GetTotalQuadraturePoints1]], [[obj_GetPoints1]]

INTERFACE GetXiDimension
  MODULE PURE FUNCTION obj_GetXiDimension(obj) RESULT(ans)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    INTEGER(I4B) :: ans
    !! number of coordinates of a point
  END FUNCTION obj_GetXiDimension
END INTERFACE GetXiDimension

!----------------------------------------------------------------------------
!                                                       GetPoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Returns the coordinates of all quadrature points
!
! Returns the coordinates of all points, without the weights.
! Use this function instead of `obj%points`, for example as the argument of
! a routine that evaluates shape functions.
!
! The result is a copy. To write into an existing array, use
! [[obj_GetQuadraturePoints_2]]. For the weights, use
! [[obj_GetQuadratureWeights1_]].
!
! For an empty object the result has no rows and no columns.
!
! Returns:
!   ans : `REAL(DFP)` - coordinates. The number of rows is
!   `GetXiDimension(obj)`, and each column is one point
!
!```fortran
! xij = GetPoints(quad)
!```
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetPoints_test_1.F90)
!
! See also: [[obj_GetPoints2]], [[obj_GetXiDimension]]

INTERFACE GetPoints
  MODULE PURE FUNCTION obj_GetPoints1(obj) RESULT(ans)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! `ans(:, j)` holds the coordinates of point `j`
  END FUNCTION obj_GetPoints1
END INTERFACE GetPoints

!----------------------------------------------------------------------------
!                                                       GetPoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Returns one coordinate of all quadrature points
!
! Returns the coordinate number `dim` of all points.
!
! @note
! `dim` must be 1 or more. If it is larger than `GetXiDimension(obj)`, the
! result is zero.
! @endnote
!
! Returns:
!   ans : `REAL(DFP)` - one coordinate of each point
!
!```fortran
! eta = GetPoints(quad, dim=2)
!```
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/GetPoints_test_1.F90)
!
! See also: [[obj_GetPoints1]]

INTERFACE GetPoints
  MODULE PURE FUNCTION obj_GetPoints2(obj, dim) RESULT(ans)
    TYPE(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    INTEGER(I4B), INTENT(IN) :: dim
    !! number of the coordinate: 1 for xi, 2 for eta, and 3 for zeta
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! `ans(j)` is the coordinate of point `j`
  END FUNCTION obj_GetPoints2
END INTERFACE GetPoints

!----------------------------------------------------------------------------
!                                                       OuterProd@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-01
! summary: Builds 2D quadrature points from two sets of 1D points
!
! Returns the tensor product of two 1D quadrature rules.
! It pairs each point of `obj1` with each point of `obj2`.
! The result has `n1 * n2` points, where `n1` and `n2` are the numbers
! of points of `obj1` and `obj2`.
!
! For the point pair `(i, j)`:
!
! 1. The first coordinate is the coordinate of point `i` of `obj1`.
! 2. The second coordinate is the coordinate of point `j` of `obj2`.
! 3. The weight is the product of the two weights.
!
! The points of `obj1` vary slowest in the result.
!
! @note
! `obj1` and `obj2` must be 1D rules, so their `txi` is 1.
! @endnote
!
! Returns:
!   ans : `TYPE(QuadraturePoint_)` - 2D quadrature points
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Outerprod_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/Outerprod_test_2.F90)
!   with reused objects
!
! See also: [[obj_Initiate1]]

INTERFACE Outerprod
  MODULE PURE FUNCTION obj_Outerprod(obj1, obj2) RESULT(ans)
    CLASS(QuadraturePoint_), INTENT(IN) :: obj1
    !! quadrature points in 1D
    CLASS(QuadraturePoint_), INTENT(IN) :: obj2
    !! quadrature points in 1D
    TYPE(QuadraturePoint_) :: ans
    !! quadrature points in 2D, `ans%txi` is 2
  END FUNCTION obj_Outerprod
END INTERFACE Outerprod

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Displays the content of a quadrature point object
!
! Prints the points and weights as a table, with one point per row.
! The columns are the point number, the coordinates `x1`, `x2` and so on,
! and the weight `w`.
! Below the table it prints the sum, minimum and maximum of the weights,
! one per line.
!
! On a terminal with colors, the table is a card, as in
! [[Display_Method:Display]]. Files and pipes get plain text.
!
! Numbers have six decimals. A column uses scientific notation if its
! largest absolute value is below `1.0E-3`, or if it is `1.0E6` or more.
!
! If `obj` has no points, it prints `msg` followed by `(empty)`.
!
! @note
! On `stdout` and `stderr`, a rule with more than 8 points shows only its
! first 4 and last 4 points. Set `full` to `.TRUE.` to show every point.
! Any other unit gets every point.
! The sum, minimum and maximum always cover all points.
! @endnote
!
! Changes:
!   - 2026-12-17: table with one point per row, summary of the weights,
!     argument `full`
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Display_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/Display_test_2.F90)
!   plain table, card, long rules and the empty case
! - [test 3](|base|QuadraturePoint/examples/Display_test_3.F90)
!   with a reused object
!
! See also: [[obj_MdEncode]]

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, msg, unitno, full)
    CLASS(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    CHARACTER(*), INTENT(IN) :: msg
    !! title of the table
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output file.
    !! The default is the unit of the current display profile.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
    !! if `.TRUE.`, shows every point on `stdout`; default is `.FALSE.`
  END SUBROUTINE obj_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                        MdEncode@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-23
! summary: Encodes the quadrature points as a markdown table
!
! Returns a markdown table of the points and weights.
! Each column is one quadrature point with the header `p1`, `p2`, and so
! on.
! The coordinate rows have the labels `x1`, `x2`, and so on.
! The last row has the label `w` and holds the weights.
!
! If `obj` has no points, the result is an empty string.
!
! Returns:
!   ans : `TYPE(String)` - markdown table
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Display_test_1.F90)
!   shows the table and the empty case
! - [test 3](|base|QuadraturePoint/examples/Display_test_3.F90)
!   with a reused object
!
! See also: [[obj_Display]]

INTERFACE MdEncode
  MODULE FUNCTION obj_MdEncode(obj) RESULT(ans)
    CLASS(QuadraturePoint_), INTENT(IN) :: obj
    !! quadrature point object
    TYPE(String) :: ans
    !! markdown table
  END FUNCTION obj_MdEncode
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                      GaussLegendreQuadrature@GaussLegendre
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss Legendre Quadrature points based on given order

! INTERFACE GaussLegendreQuadrature
!   MODULE FUNCTION getGaussLegendreQP1(refelem, order) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: order
!     !! order of accuracy in each direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreQP1
! END INTERFACE GaussLegendreQuadrature

!----------------------------------------------------------------------------
!                                      GaussLegendreQuadrature@GaussLegendre
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss-Legendre Quadrature points

! INTERFACE GaussLegendreQuadrature
!   MODULE FUNCTION getGaussLegendreQP2(refelem, nips) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: nips(:)
!     !! number of integration points
!     !! IF size(nips) = 1, then sqrt(nips(1)) points are used in both dirn
!     !! IF size(nips) = 2, then in x1 direction nips(1) points and in
!     !! x2 direction nips(2) points are used.
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreQP2
! END INTERFACE GaussLegendreQuadrature

!----------------------------------------------------------------------------
!                                      GaussLegendreQuadrature@GaussLegendre
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss Legendre Quadrature points based on given order

! INTERFACE GaussLegendreQuadrature
!   MODULE FUNCTION getGaussLegendreQP3(refelem, p, q, r) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: p
!     !! order of accuracy in x1 direction
!     INTEGER(I4B), INTENT(IN) :: q
!     !! order of accuracy in x2 direction
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: r
!     !! order of accuracy in x3 direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreQP3
! END INTERFACE GaussLegendreQuadrature

!----------------------------------------------------------------------------
!                         GaussLegendreLobattoQuadrature@GaussLegendreLobatto
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss LegendreLobatto Quadrature points

! INTERFACE GaussLegendreLobattoQuadrature
!   MODULE FUNCTION getGaussLegendreLobattoQP1(refelem, order) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: order
!     !! order of accuracy in each direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreLobattoQP1
! END INTERFACE GaussLegendreLobattoQuadrature

!----------------------------------------------------------------------------
!                         GaussLegendreLobattoQuadrature@GaussLegendreLobatto
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss-LegendreLobatto Quadrature points

! INTERFACE GaussLegendreLobattoQuadrature
!   MODULE FUNCTION getGaussLegendreLobattoQP2(refelem, nips) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: nips(:)
!     !! number of integration points
!     !! IF size(nips) = 1, then sqrt(nips(1)) points are used in both dirn
!     !! IF size(nips) = 2, then in x1 direction nips(1) points and in
!     !! x2 direction nips(2) points are used.
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreLobattoQP2
! END INTERFACE GaussLegendreLobattoQuadrature

!----------------------------------------------------------------------------
!                       GaussLegendreLobattoQuadrature@GaussLegendreLobatto
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss LegendreLobatto Quadrature points

! INTERFACE GaussLegendreLobattoQuadrature
!   MODULE FUNCTION getGaussLegendreLobattoQP3(refelem, p, q, r) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: p
!     !! order of accuracy in x1 direction
!     INTEGER(I4B), INTENT(IN) :: q
!     !! order of accuracy in x2 direction
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: r
!     !! order of accuracy in x3 direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreLobattoQP3
! END INTERFACE GaussLegendreLobattoQuadrature

!----------------------------------------------------------------------------
!                   GaussLegendreRadauLeftQuadrature@GaussLegendreRadauLeft
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the LegendreRadauLeft Quadrature points

! INTERFACE GaussLegendreRadauLeftQuadrature
!   MODULE FUNCTION getGaussLegendreRadauLeftQP1(refelem, order) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: order
!     !! order of accuracy in each direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreRadauLeftQP1
! END INTERFACE GaussLegendreRadauLeftQuadrature

!----------------------------------------------------------------------------
!                   GaussLegendreRadauLeftQuadrature@GaussLegendreRadauLeft
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss-LegendreRadauLeft Quadrature points

! INTERFACE GaussLegendreRadauLeftQuadrature
!   MODULE FUNCTION getGaussLegendreRadauLeftQP2(refelem, nips) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: nips(:)
!     !! number of integration points
!     !! IF size(nips) = 1, then sqrt(nips(1)) points are used in both dirn
!     !! IF size(nips) = 2, then in x1 direction nips(1) points and in
!     !! x2 direction nips(2) points are used.
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreRadauLeftQP2
! END INTERFACE GaussLegendreRadauLeftQuadrature

!----------------------------------------------------------------------------
!                   GaussLegendreRadauLeftQuadrature@GaussLegendreRadauLeft
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss LegendreRadauLeft Quadrature points

! INTERFACE GaussLegendreRadauLeftQuadrature
!   MODULE FUNCTION getGaussLegendreRadauLeftQP3(refelem, p, q, r) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: p
!     !! order of accuracy in x1 direction
!     INTEGER(I4B), INTENT(IN) :: q
!     !! order of accuracy in x2 direction
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: r
!     !! order of accuracy in x3 direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreRadauLeftQP3
! END INTERFACE GaussLegendreRadauLeftQuadrature

!----------------------------------------------------------------------------
!                  GaussLegendreRadauRightQuadrature@GaussLegendreRadauRight
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the LegendreRadauRight Quadrature points

! INTERFACE GaussLegendreRadauRightQuadrature
!   MODULE FUNCTION getGaussLegendreRadauRightQP1(refelem, order) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: order
!     !! order of accuracy in each direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreRadauRightQP1
! END INTERFACE GaussLegendreRadauRightQuadrature

!----------------------------------------------------------------------------
!                  GaussLegendreRadauRightQuadrature@GaussLegendreRadauRight
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss-LegendreRadauRight Quadrature points

! INTERFACE GaussLegendreRadauRightQuadrature
!   MODULE FUNCTION getGaussLegendreRadauRightQP2(refelem, nips) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: nips(:)
!     !! number of integration points
!     !! IF size(nips) = 1, then sqrt(nips(1)) points are used in both dirn
!     !! IF size(nips) = 2, then in x1 direction nips(1) points and in
!     !! x2 direction nips(2) points are used.
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreRadauRightQP2
! END INTERFACE GaussLegendreRadauRightQuadrature

!----------------------------------------------------------------------------
!                  GaussLegendreRadauRightQuadrature@GaussLegendreRadauRight
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 23 July 2021
! summary: Returns the Gauss LegendreRadauRight Quadrature points

! INTERFACE GaussLegendreRadauRightQuadrature
!   MODULE FUNCTION getGaussLegendreRadauRightQP3(refelem, p, q, r) RESULT(obj)
!     CLASS(ReferenceElement_), INTENT(IN) :: refelem
!     INTEGER(I4B), INTENT(IN) :: p
!     !! order of accuracy in x1 direction
!     INTEGER(I4B), INTENT(IN) :: q
!     !! order of accuracy in x2 direction
!     INTEGER(I4B), OPTIONAL, INTENT(IN) :: r
!     !! order of accuracy in x3 direction
!     TYPE(QuadraturePoint_) :: obj
!   END FUNCTION getGaussLegendreRadauRightQP3
! END INTERFACE GaussLegendreRadauRightQuadrature

!----------------------------------------------------------------------------
!                              InitiateFacetQuadrature@FacetQuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Builds the quadrature points on one face of a cell from the
! order of the integrand
!
! Builds a quadrature rule on the face `localFaceNumber` of a cell.
! It returns the rule twice.
!
! 1. `facetQuad` holds the 1D rule on the face, on the interval [-1, 1].
! 2. `obj` holds the same points mapped to the face of the cell.
!
! The same `order` and `quadratureType` apply in every direction.
! The routine needs only the vertex coordinates `xij`, not a reference
! element object.
!
! The routine handles triangle and quadrangle cells.
! For other element shapes it leaves `obj` and `facetQuad` unchanged.
! Debug builds stop with an error instead.
!
! @note
! `domainName` is not used.
! @endnote
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_1.F90)
!
! See also: [[obj_InitiateFacetQuadrature3]]

INTERFACE InitiateFacetQuadrature
  MODULE SUBROUTINE obj_InitiateFacetQuadrature1(obj, facetQuad, &
                                                 localFaceNumber, elemType, &
                                                 domainName, order, &
                                                 quadratureType, &
                                                 alpha, beta, lambda, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature points on the face, in the coordinates of the cell.
    !! `obj%nrow` is `nsd + 1`, and row `obj%nrow` holds the weights.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! quadrature points of the 1D face rule on [-1, 1].
    !! `facetQuad%points` has 2 rows, the last row holds the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the cell, starting from 1
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type of the cell, for example `Triangle3` or `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`.
    !! The routine does not use it.
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! quadrature type, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft`,
    !! `GaussLegendreRadauRight` or a `GaussChebyshev` type
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates of the cell, one vertex per column.
    !! The shape is `nsd` by the number of vertices.
  END SUBROUTINE obj_InitiateFacetQuadrature1
END INTERFACE InitiateFacetQuadrature

!----------------------------------------------------------------------------
!                             InitiateFacetQuadrature@FacetQuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Builds the quadrature points on one face of a cell from the
! number of points
!
! Builds a quadrature rule on the face `localFaceNumber` of a cell.
! The caller gives the number of points `nips` instead of the order.
! The same `nips` and `quadratureType` apply in every direction.
!
! The routine forwards the call to [[obj_InitiateFacetQuadrature4]].
!
! Changes:
!   - 2026-12-11: The routine now builds the rule, it did nothing before
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_1.F90)
! - [test 2](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_2.F90)
! - [test 3](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_3.F90)
!   with reused objects
!
! See also: [[obj_InitiateFacetQuadrature1]]

INTERFACE InitiateFacetQuadrature
  MODULE SUBROUTINE obj_InitiateFacetQuadrature2(obj, facetQuad, &
                                                 localFaceNumber, elemType, &
                                                 domainName, nips, &
                                                 quadratureType, alpha, &
                                                 beta, lambda, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature points on the face, in the coordinates of the cell
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! quadrature points of the 1D face rule on [-1, 1]
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the cell, starting from 1
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type of the cell, for example `Triangle3` or `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of integration points in each direction
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! quadrature type, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft`,
    !! `GaussLegendreRadauRight` or a `GaussChebyshev` type
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates of the cell, one vertex per column.
    !! The shape is `nsd` by the number of vertices.
  END SUBROUTINE obj_InitiateFacetQuadrature2
END INTERFACE InitiateFacetQuadrature

!----------------------------------------------------------------------------
!                              InitiateFacetQuadrature@FacetQuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Builds the quadrature points on one face of a cell, with an
! order and a quadrature type for each direction
!
! Builds a quadrature rule on the face `localFaceNumber` of a cell.
! It returns the rule twice.
!
! 1. `facetQuad` holds the 1D rule on the face, on the interval [-1, 1].
! 2. `obj` holds the same points mapped to the face of the cell.
!
! The routine handles triangle and quadrangle cells.
! A face of these cells is a line.
! The routine reads only `p`, `quadratureType1`, `alpha1`, `beta1`
! and `lambda1`.
! It ignores the arguments for the second and third direction.
!
! For other element shapes it leaves `obj` and `facetQuad` unchanged.
! Debug builds stop with an error instead.
!
! @note
! `domainName` is not used.
! @endnote
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_1.F90)
!   calls this routine through [[obj_InitiateFacetQuadrature1]]
!
! See also: [[obj_InitiateFacetQuadrature1]]

INTERFACE InitiateFacetQuadrature
  MODULE SUBROUTINE obj_InitiateFacetQuadrature3(obj, facetQuad, &
                                                 localFaceNumber, elemType, &
                                                 domainName, p, q, r, &
                                                 quadratureType1, &
                                                 quadratureType2, &
                                                 quadratureType3, &
                                                 alpha1, beta1, lambda1, &
                                                 alpha2, beta2, lambda2, &
                                                 alpha3, beta3, lambda3, &
                                                 xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature points on the face, in the coordinates of the cell.
    !! `obj%nrow` is `nsd + 1`, and row `obj%nrow` holds the weights.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! quadrature points of the 1D face rule on [-1, 1].
    !! `facetQuad%points` has 2 rows, the last row holds the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the cell, starting from 1
    INTEGER(I4B), INTENT(IN) :: elemtype
    !! element type of the cell, for example `Triangle3` or `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`.
    !! The routine does not use it.
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the integrand in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the integrand in the y direction, not used
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction, not used
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! quadrature type of the face rule, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft`,
    !! `GaussLegendreRadauRight` or a `GaussChebyshev` type
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! quadrature type in the y direction, not used
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! quadrature type in the z direction, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters of the face rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and ultraspherical parameters in the z direction, not used
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates of the cell, one vertex per column.
    !! The shape is `nsd` by the number of vertices.
  END SUBROUTINE obj_InitiateFacetQuadrature3
END INTERFACE InitiateFacetQuadrature

!----------------------------------------------------------------------------
!                              InitiateFacetQuadrature@FacetQuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-05-21
! summary: Builds the quadrature points on one face of a cell, with a
! number of points for each direction
!
! Builds a quadrature rule on the face `localFaceNumber` of a cell.
! It returns the rule twice.
!
! 1. `facetQuad` holds the 1D rule on the face, on the interval [-1, 1].
! 2. `obj` holds the same points mapped to the face of the cell.
!
! The routine handles triangle and quadrangle cells.
! A face of these cells is a line.
! The routine reads only `nipsx`, `quadratureType1`, `alpha1`, `beta1`
! and `lambda1`.
! It ignores the arguments for the second and third direction.
!
! For other element shapes it leaves `obj` and `facetQuad` unchanged.
! Debug builds stop with an error instead.
!
! @note
! `domainName` is not used.
! @endnote
!
! Changes:
!   - 2026-12-11: The routine now builds the rule, it did nothing before
!
! Examples
!
! - [test 2](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_2.F90)
! - [test 3](|base|QuadraturePoint/examples/InitiateFacetQuadrature_test_3.F90)
!   with reused objects
!
! See also: [[obj_InitiateFacetQuadrature3]]

INTERFACE InitiateFacetQuadrature
  MODULE SUBROUTINE obj_InitiateFacetQuadrature4(obj, facetQuad, &
                                                 localFaceNumber, &
                                                 elemType, domainName, &
                                                 nipsx, nipsy, nipsz, &
                                                 quadratureType1, &
                                                 quadratureType2, &
                                                 quadratureType3, &
                                                 alpha1, beta1, &
                                                 lambda1, &
                                                 alpha2, beta2, lambda2, &
                                                 alpha3, beta3, lambda3, xij)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature points on the face, in the coordinates of the cell
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! quadrature points of the face rule
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the cell, starting from 1
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type of the cell, for example `Triangle3` or `Quadrangle4`
    CHARACTER(*), INTENT(IN) :: domainName
    !! domain of the reference element, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of integration points in the x direction
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of integration points in the y direction
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of integration points in the z direction
    INTEGER(I4B), INTENT(IN) :: quadratureType1
    !! quadrature type in the x direction, for example `GaussLegendre`,
    !! `GaussLegendreLobatto`, `GaussLegendreRadauLeft`,
    !! `GaussLegendreRadauRight` or a `GaussChebyshev` type
    INTEGER(I4B), INTENT(IN) :: quadratureType2
    !! quadrature type in the y direction
    INTEGER(I4B), INTENT(IN) :: quadratureType3
    !! quadrature type in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and ultraspherical parameters in the z direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates of the cell, one vertex per column.
    !! The shape is `nsd` by the number of vertices.
  END SUBROUTINE obj_InitiateFacetQuadrature4
END INTERFACE InitiateFacetQuadrature

!----------------------------------------------------------------------------
!                                                              Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-29
! summary: Sets the quadrature points and weights from an array
!
! Copies `points` into `obj`, and sets `obj%nrow`, `obj%ncol` and `obj%txi`.
! It does the same as [[obj_Initiate1]].
!
! `obj` need not have the same size before the call.
!
! Examples
!
! - [test 1](|base|QuadraturePoint/examples/Set_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Set2]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set1(obj, points)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(IN) :: points(:, :)
    !! quadrature points and weights.
    !! `points(:, i)` holds point `i`.
    !! The last row holds the weight.
    !! The other rows hold the coordinates.
  END SUBROUTINE obj_Set1
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Sets the quadrature points and weights from two arrays
!
! Copies the coordinates in `points` and the weights in `weights` into
! `obj`. The number of coordinates is the number of rows of `points`. The
! number of quadrature points is the number of columns of `points`.
!
! `obj` need not have the same size before the call.
!
! Examples
!
! - [test 2](|base|QuadraturePoint/examples/Set_test_2.F90)
!
! See also: [[obj_Set1]], [[obj_GetPoints1]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set2(obj, points, weights)
    TYPE(QuadraturePoint_), INTENT(INOUT) :: obj
    !! quadrature point object
    REAL(DFP), INTENT(IN) :: points(:, :)
    !! `points(:, j)` holds the coordinates of point `j`, without the weight
    REAL(DFP), INTENT(IN) :: weights(:)
    !! `weights(j)` is the weight of point `j`.
    !! It needs at least as many entries as `points` has columns.
  END SUBROUTINE obj_Set2
END INTERFACE Set

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE QuadraturePoint_Method

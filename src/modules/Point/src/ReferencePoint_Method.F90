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
! date: 2021-06-18
! summary: Methods for the point reference element [[ReferencePoint_]]
!
! This module builds a point reference element.
! It also gives the measure, quality and node count of that element.

MODULE ReferencePoint_Method
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
PUBLIC :: Initiate
PUBLIC :: ReferencePoint
PUBLIC :: ReferencePoint_Pointer
PUBLIC :: HighOrderElement_Point
PUBLIC :: Measure_Simplex_Point
PUBLIC :: Point_Quality
PUBLIC :: Quality_Point
PUBLIC :: TotalNodesInElement_Point

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Initiates a point reference element
!
! This routine sets up `obj` as a [[ReferencePoint_]] element.
! The element has one node and order 0.
! The routine sets every component, so you can use `obj` again.
! The domain name is `"GENERAL"`.
! The interpolation point type is `Equidistance`.
!
! The node coordinate is `XiJ`.
! If `XiJ` is absent, the coordinate is zero.
!
! @note
! `XiJ` must have shape `[3, 1]`, that is, the x, y and z coordinates.
! A debug build stops with an error for any other shape.
! @endnote
!
! Examples
!
! - [test 1](|base|Point/examples/Initiate_test_1.F90)
! - [test 2](|base|Point/examples/Initiate_test_2.F90)
!
! See also: [[ReferencePoint]], [[ReferencePoint_Pointer]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE refPoint_Initiate(obj, NSD, XiJ)
    CLASS(ReferencePoint_), INTENT(INOUT) :: obj
    !! The point element to set up
    INTEGER(I4B), INTENT(IN) :: NSD
    !! Spatial dimension of the problem
    REAL(DFP), INTENT(IN), OPTIONAL :: XiJ(:, :)
    !! Nodal coordinates, shape `[3, 1]`; default is zero
  END SUBROUTINE refPoint_Initiate
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                    ReferencePoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Returns a point reference element
!
! This function returns a [[ReferencePoint_]] element.
! The element has one node and order 0.
!
! The node coordinate is `XiJ`.
! If `XiJ` is absent, the coordinate is zero.
!
! @note
! `XiJ` must have shape `[3, 1]`, that is, the x, y and z coordinates.
! A debug build stops with an error for any other shape.
! @endnote
!
! Examples
!
! - [test 1](|base|Point/examples/ReferencePoint_test_1.F90)
!
! See also: [[Initiate]], [[ReferencePoint_Pointer]]

INTERFACE ReferencePoint
  MODULE PURE FUNCTION refPoint_Constructor1(NSD, XiJ) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: NSD
    !! Spatial dimension of the problem
    REAL(DFP), INTENT(IN), OPTIONAL :: XiJ(:, :)
    !! Nodal coordinates, shape `[3, 1]`; default is zero
    TYPE(ReferencePoint_) :: obj
    !! The point element
  END FUNCTION refPoint_Constructor1
END INTERFACE ReferencePoint

!----------------------------------------------------------------------------
!                                             ReferencePoint_Pointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Returns a pointer to a new point reference element
!
! This function allocates a [[ReferencePoint_]] element and returns a
! pointer to it.
!
! The node coordinate is `XiJ`.
! If `XiJ` is absent, the coordinate is zero.
!
! @note
! `XiJ` must have shape `[3, 1]`, that is, the x, y and z coordinates.
! A debug build stops with an error for any other shape.
! @endnote
!
! Examples
!
! - [test 1](|base|Point/examples/ReferencePoint_Pointer_test_1.F90)
!
! See also: [[Initiate]], [[ReferencePoint]]

INTERFACE ReferencePoint_Pointer
  MODULE PURE FUNCTION refPoint_Constructor_1(NSD, XiJ) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: NSD
    !! Spatial dimension of the problem
    REAL(DFP), INTENT(IN), OPTIONAL :: XiJ(:, :)
    !! Nodal coordinates, shape `[3, 1]`; default is zero
    CLASS(ReferencePoint_), POINTER :: obj
    !! Pointer to the new point element
  END FUNCTION refPoint_Constructor_1
END INTERFACE ReferencePoint_Pointer

!----------------------------------------------------------------------------
!                                                   LagrangeElement@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns the high order Lagrange element of a point element
!
! A point has only one node at every order.
! This routine copies `RefElem` into `obj`.
! It ignores `Order` and `ipType`.
!
! Examples
!
! - [test 1](|base|Point/examples/HighOrderElement_Point_test_1.F90)

INTERFACE
  MODULE PURE SUBROUTINE highOrderElement_Point(RefElem, Order, obj, ipType)
    CLASS(ReferenceElement_), INTENT(IN) :: RefElem
    !! The linear point element
    INTEGER(I4B), INTENT(IN) :: Order
    !! Order of the element to generate; not used
    CLASS(ReferenceElement_), INTENT(INOUT) :: obj
    !! The generated element, a copy of `RefElem`
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type; not used
  END SUBROUTINE highOrderElement_Point
END INTERFACE

!----------------------------------------------------------------------------
!                                                      MeasureSimplex@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-03
! summary: Returns the measure of a point element
!
! The measure of a point is always zero.
! The generic form is [[ReferenceElement_Method:MeasureSimplex]].
!
! Returns:
!   Ans : REAL(DFP) - zero
!
! Examples
!
! - [test 1](|base|Point/examples/Measure_Simplex_Point_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Measure_Simplex_Point(RefElem, XiJ) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: RefElem
    !! The point element; not used
    REAL(DFP), INTENT(IN) :: XiJ(:, :)
    !! Nodal coordinates; not used
    REAL(DFP) :: Ans
    !! The measure, always zero
  END FUNCTION Measure_Simplex_Point
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Point_quality
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Returns the quality of a point element
!
! A point has no shape to measure.
! This function always returns zero.
!
! Returns:
!   Ans : REAL(DFP) - zero
!
! Examples
!
! - [test 1](|base|Point/examples/Quality_Point_test_1.F90)

INTERFACE Quality_Point
  MODULE PURE FUNCTION Point_Quality(refelem, xij, measure) RESULT(Ans)
    CLASS(ReferencePoint_), INTENT(IN) :: refelem
    !! The point element; not used
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates; not used
    INTEGER(I4B), INTENT(IN) :: measure
    !! Quality measure; not used
    REAL(DFP) :: Ans
    !! The quality, always zero
  END FUNCTION Point_Quality
END INTERFACE Quality_Point

!----------------------------------------------------------------------------
!                                                   TotalNodesInElement_Point
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2024-04-14
! summary: Returns the number of nodes in a point element
!
! This function returns 1 if `elemType` is `Point`.
! For any other element type it returns 0.
!
! Returns:
!   Ans : INTEGER(I4B) - number of nodes
!
! Examples
!
! - [test 1](|base|Point/examples/TotalNodesInElement_Point_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION TotalNodesInElement_Point(elemType) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Point`
    INTEGER(I4B) :: Ans
    !! Number of nodes
  END FUNCTION TotalNodesInElement_Point
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ReferencePoint_Method

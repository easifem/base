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
! date:         3 March 2021
! summary:  Constructor methods for [[Quadraturepoints_]]

SUBMODULE(QuadraturePoint_Method) GetMethods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE PrismInterpolationUtility, ONLY: QuadratureNumber_Prism
USE PyramidInterpolationUtility, ONLY: QuadratureNumber_Pyramid
USE QuadrangleInterpolationUtility, ONLY: QuadratureNumber_Quadrangle
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: ElementTopology
USE TetrahedronInterpolationUtility, ONLY: QuadratureNumber_Tetrahedron
USE TriangleInterpolationUtility, ONLY: QuadratureNumber_Triangle
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                       SIZE
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Size
IF (dims .EQ. 1) THEN
  ans = obj%nrow
ELSE
  ans = obj%ncol
END IF
END PROCEDURE obj_Size

!----------------------------------------------------------------------------
!                                                  getTotalQuadraturepoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalQuadraturepoints1
ans = obj%ncol
END PROCEDURE obj_GetTotalQuadraturepoints1

!----------------------------------------------------------------------------
!                                                             GetXiDimension
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetXiDimension
ans = obj%txi
END PROCEDURE obj_GetXiDimension

!----------------------------------------------------------------------------
!                                                                  GetPoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPoints1
CALL Reallocate(ans, obj%txi, obj%ncol)
ans(1:obj%txi, 1:obj%ncol) = obj%points(1:obj%txi, 1:obj%ncol)
END PROCEDURE obj_GetPoints1

!----------------------------------------------------------------------------
!                                                                  GetPoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPoints2
CALL Reallocate(ans, obj%ncol)
IF (dim .LE. obj%txi) THEN
  ans(1:obj%ncol) = obj%points(dim, 1:obj%ncol)
END IF
END PROCEDURE obj_GetPoints2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalQuadraturePoints2
INTEGER(I4B) :: topo, myint(3)

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (TypeElemNameOpt%line)
  ans = QuadratureNumber_Line(order=p, quadtype=quadratureType1)

CASE (TypeElemNameOpt%triangle)
  ans = QuadratureNumber_Triangle(order=p, quadtype=quadratureType1)

CASE (TypeElemNameOpt%quadrangle)
  myint(1:2) = QuadratureNumber_Quadrangle(p=p, q=q, &
                                           quadType1=quadratureType1, &
                                           quadType2=quadratureType2)
  ans = myint(1) * myint(2)

CASE (TypeElemNameOpt%tetrahedron)
  ans = QuadratureNumber_Tetrahedron(order=p, quadtype=quadratureType1)

CASE (TypeElemNameOpt%hexahedron)
  myint(1:3) = QuadratureNumber_Hexahedron(p=p, q=q, r=r, &
                                           quadType1=quadratureType1, &
                                           quadType2=quadratureType2, &
                                           quadType3=quadratureType3)
  ans = PRODUCT(myint)

CASE (TypeElemNameOpt%prism)
  ans = QuadratureNumber_Prism(orderxy=p, orderz=r, &
                               quadType1=quadratureType1, &
                               quadType2=quadratureType3)

CASE (TypeElemNameOpt%pyramid)
  ans = QuadratureNumber_Pyramid(p=p, q=q, r=r, &
                                 quadType1=quadratureType1, &
                                 quadType2=quadratureType2)

CASE DEFAULT
  ans = 0

#ifdef DEBUG_VER
  CALL ErrorMsg(msg="No case found for given topo", &
                file=__FILE__, &
                routine="obj_GetTotalQuadraturePoints2()", &
                line=__LINE__, &
                unitno=stderr)

  STOP "No case found for given topo"
#endif

END SELECT

END PROCEDURE obj_GetTotalQuadraturePoints2

!----------------------------------------------------------------------------
!                                                         getQuadraturepoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePoints1
points = math%zero
weights = math%zero
IF (num .LE. obj%ncol) THEN
  points(1:obj%txi) = obj%points(1:obj%txi, num)
  weights = obj%points(obj%txi + 1, num)
END IF
END PROCEDURE obj_GetQuadraturePoints1

!----------------------------------------------------------------------------
!                                                         getQuadraturepoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePoints2
CALL Reallocate(points, 3, obj%ncol)
CALL Reallocate(weights, obj%ncol)
IF (obj%ncol .EQ. 0) RETURN

points(1:obj%txi, 1:obj%ncol) = obj%points(1:obj%txi, 1:obj%ncol)
weights(1:obj%ncol) = obj%points(obj%txi + 1, 1:obj%ncol)
END PROCEDURE obj_GetQuadraturePoints2

!----------------------------------------------------------------------------
!                                                       GetQuadratureWeights
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadratureWeights1_
tsize = obj%ncol
IF (tsize .EQ. 0) RETURN

weights(1:tsize) = obj%points(obj%txi + 1, 1:tsize)
END PROCEDURE obj_GetQuadratureWeights1_

!----------------------------------------------------------------------------
!                                                         getQuadraturepoints
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePoints_1
nrow = 3
ncol = obj%ncol
IF (ncol .EQ. 0) RETURN

points(1:nrow, 1:ncol) = math%zero
points(1:obj%txi, 1:ncol) = obj%points(1:obj%txi, 1:ncol)
weights(1:ncol) = obj%points(obj%nrow, 1:ncol)
END PROCEDURE obj_GetQuadraturePoints_1

!----------------------------------------------------------------------------
!                                                       GetQuadraturePoints_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetQuadraturePoints_2
nrow = obj%txi
ncol = obj%ncol
points(1:nrow, 1:ncol) = obj%points(1:nrow, 1:ncol)
END PROCEDURE obj_GetQuadraturePoints_2

!----------------------------------------------------------------------------
!                                                                Outerprod
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Outerprod
INTEGER(I4B) :: n
INTEGER(I4B) :: ii, a, b

n = obj1%ncol * obj2%ncol

CALL Initiate(obj=ans, txi=2, tpoints=n)

DO ii = 1, obj1%ncol
  a = (ii - 1) * obj2%ncol + 1
  b = ii * obj2%ncol
  ans%points(1, a:b) = obj1%points(1, ii)
  ans%points(2, a:b) = obj2%points(1, 1:obj2%ncol)
  ans%points(3, a:b) = obj1%points(2, ii) * obj2%points(2, 1:obj2%ncol)
END DO

END PROCEDURE obj_Outerprod

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE GetMethods

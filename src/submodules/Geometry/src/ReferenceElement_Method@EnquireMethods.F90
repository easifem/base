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
! date: 1 March 2021
! summary: This sumodule contains method for geometry

SUBMODULE(ReferenceElement_Method) EnquireMethods
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Triangle12
USE GlobalData, ONLY: Triangle15b
USE GlobalData, ONLY: Triangle9
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 isVolume
!----------------------------------------------------------------------------

MODULE PROCEDURE isVolume1
ans = Elem_XiDimension1(elemType) .EQ. 3
END PROCEDURE isVolume1

!----------------------------------------------------------------------------
!                                                                 isVolume
!----------------------------------------------------------------------------

MODULE PROCEDURE isVolume2
ans = isVolume1(obj%name)
END PROCEDURE isVolume2

!----------------------------------------------------------------------------
!                                                                 isSurface
!----------------------------------------------------------------------------

MODULE PROCEDURE isSurface1
ans = Elem_XiDimension1(elemType) .EQ. 2
END PROCEDURE isSurface1

!----------------------------------------------------------------------------
!                                                                 isSurface
!----------------------------------------------------------------------------

MODULE PROCEDURE isSurface2
ans = isSurface1(obj%name)
END PROCEDURE isSurface2

!----------------------------------------------------------------------------
!                                                                 isLine
!----------------------------------------------------------------------------

MODULE PROCEDURE isLine1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%line
END PROCEDURE isLine1

!----------------------------------------------------------------------------
!                                                                 isLine
!----------------------------------------------------------------------------

MODULE PROCEDURE isLine2
ans = isLine1(obj%name)
END PROCEDURE isLine2

!----------------------------------------------------------------------------
!                                                                 isPoint
!----------------------------------------------------------------------------

MODULE PROCEDURE isPoint1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%point
END PROCEDURE isPoint1

!----------------------------------------------------------------------------
!                                                                 isPoint
!----------------------------------------------------------------------------

MODULE PROCEDURE isPoint2
ans = isPoint1(obj%name)
END PROCEDURE isPoint2

!----------------------------------------------------------------------------
!                                                                 isTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE isTriangle1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%triangle
END PROCEDURE isTriangle1

!----------------------------------------------------------------------------
!                                                                 isTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE isTriangle2
ans = isTriangle1(obj%name)
END PROCEDURE isTriangle2

!----------------------------------------------------------------------------
!                                                               isQuadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE isQuadrangle1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%quadrangle
END PROCEDURE isQuadrangle1

!----------------------------------------------------------------------------
!                                                               isQuadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE isQuadrangle2
ans = isQuadrangle1(obj%name)
END PROCEDURE isQuadrangle2

!----------------------------------------------------------------------------
!                                                            isTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE isTetrahedron1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%tetrahedron
END PROCEDURE isTetrahedron1

!----------------------------------------------------------------------------
!                                                              isTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE isTetrahedron2
ans = isTetrahedron1(obj%name)
END PROCEDURE isTetrahedron2

!----------------------------------------------------------------------------
!                                                               isHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE isHexahedron1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%hexahedron
END PROCEDURE isHexahedron1

!----------------------------------------------------------------------------
!                                                               isHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE isHexahedron2
ans = isHexahedron1(obj%name)
END PROCEDURE isHexahedron2

!----------------------------------------------------------------------------
!                                                                    isPrism
!----------------------------------------------------------------------------

MODULE PROCEDURE isPrism1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%prism
END PROCEDURE isPrism1

!----------------------------------------------------------------------------
!                                                                   isPrism
!----------------------------------------------------------------------------

MODULE PROCEDURE isPrism2
ans = isPrism1(obj%name)
END PROCEDURE isPrism2

!----------------------------------------------------------------------------
!                                                                  isPyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE isPyramid1
ans = refelem_ElementTopology1(elemType) .EQ. TypeElemNameOpt%pyramid
END PROCEDURE isPyramid1

!----------------------------------------------------------------------------
!                                                                 isPyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE isPyramid2
ans = isPyramid1(obj%name)
END PROCEDURE isPyramid2

!----------------------------------------------------------------------------
!                                                        isSerendipityElement
!----------------------------------------------------------------------------

MODULE PROCEDURE isSerendipityElement1
SELECT CASE (elemType)
CASE (Triangle9, Triangle12, Triangle15b, Quadrangle8, &
      Hexahedron20, Prism15, Pyramid13)
  ans = .TRUE.
CASE DEFAULT
  ans = .FALSE.
END SELECT
END PROCEDURE isSerendipityElement1

!----------------------------------------------------------------------------
!                                                     isSerendipityElement
!----------------------------------------------------------------------------

MODULE PROCEDURE isSerendipityElement2
ans = isSerendipityElement1(obj%name)
END PROCEDURE isSerendipityElement2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE EnquireMethods

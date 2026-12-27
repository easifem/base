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

SUBMODULE(ReferenceElement_Method) FacetElementMethods
USE BaseType, ONLY: TypeElemNameOpt
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: stderr
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE MappingUtility, ONLY: BarycentricCoordTriangle_
USE MappingUtility, ONLY: FromBiUnitQuadrangle2Quadrangle_
USE MappingUtility, ONLY: FromBiunitLine2Segment_
USE QuadrangleInterpolationUtility, ONLY: FacetConnectivity_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE ReferenceHexahedron_Method, ONLY: FacetElements_Hexahedron
USE ReferenceHexahedron_Method, ONLY: FacetTopology_Hexahedron
USE ReferenceLine_Method, ONLY: FacetElements_Line
USE ReferenceLine_Method, ONLY: FacetTopology_Line
USE ReferencePrism_Method, ONLY: FacetElements_Prism
USE ReferencePrism_Method, ONLY: FacetTopology_Prism
USE ReferencePyramid_Method, ONLY: FacetElements_Pyramid
USE ReferencePyramid_Method, ONLY: FacetTopology_Pyramid
USE ReferenceQuadrangle_Method, ONLY: FacetElements_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: FacetTopology_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: GetEdgeConnectivity_Quadrangle
USE ReferenceTetrahedron_Method, ONLY: FacetElements_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: FacetTopology_Tetrahedron
USE ReferenceTriangle_Method, ONLY: FacetElements_Triangle
USE ReferenceTriangle_Method, ONLY: FacetTopology_Triangle
USE ReferenceTriangle_Method, ONLY: GetEdgeConnectivity_Triangle
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TriangleInterpolationUtility, ONLY: FacetConnectivity_Triangle
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                               FacetMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE Facet_Matrix_refelem
INTEGER(I4B) :: xicell, T(4), i, istart, iend, max_nns, nns, tFacet
T(1) = 0
DO i = 2, 4
  T(i) = SUM(refelem%entityCounts(1:i - 1))
END DO

xicell = refelem%xiDimension

SELECT CASE (xicell)
CASE (0)
  ! a point or an empty element has no facets
  ALLOCATE (FM(0, 3))

CASE (1)
  tFacet = 2
  istart = 1
  iend = 2
  max_nns = 2
  ALLOCATE (FM(tFacet, max_nns + 3))
  FM = 0
  DO i = 0, tFacet - 1
    FM(i + 1, 1) = refelem%topology(istart + i)%name
    FM(i + 1, 2) = refelem%topology(istart + i)%xiDimension
    nns = SIZE(refelem%topology(istart + i)%nptrs)
    FM(i + 1, 3) = nns
    FM(i + 1, 4:(3 + nns)) = refelem%topology(istart + i)%nptrs
  END DO

! CASE (2, 3)
CASE DEFAULT
  tFacet = refelem%entityCounts(xicell)
  istart = T(xicell) + 1
  iend = T(xicell) + tFacet
  max_nns = 0
  DO i = istart, iend
    nns = SIZE(refelem%topology(i)%nptrs)
    IF (MAX_NNS .LT. NNS) max_nns = nns
  END DO
  ALLOCATE (FM(tFacet, max_nns + 3))
  FM = 0
  DO i = 0, tFacet - 1
    FM(i + 1, 1) = refelem%topology(istart + i)%name
    FM(i + 1, 2) = refelem%topology(istart + i)%xiDimension
    nns = SIZE(refelem%topology(istart + i)%nptrs)
    FM(i + 1, 3) = nns
    FM(i + 1, 4:(3 + nns)) = refelem%topology(istart + i)%nptrs
  END DO
END SELECT

END PROCEDURE Facet_Matrix_refelem

!----------------------------------------------------------------------------
!                                                             FacetElements
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_GetFacetElements1
INTEGER(I4B) :: topo

topo = ElementTopology(refelem)

SELECT CASE (topo)
CASE (TypeElemNameOpt%Line)
  CALL FacetElements_Line(refelem=refelem, ans=ans)

CASE (TypeElemNameOpt%Triangle)
  CALL FacetElements_Triangle(refelem=refelem, ans=ans)

CASE (TypeElemNameOpt%Quadrangle)
  CALL FacetElements_Quadrangle(refelem=refelem, ans=ans)

CASE (TypeElemNameOpt%Tetrahedron)
  CALL FacetElements_Tetrahedron(refelem=refelem, ans=ans)

CASE (TypeElemNameOpt%Hexahedron)
  CALL FacetElements_Hexahedron(refelem=refelem, ans=ans)

CASE (TypeElemNameOpt%Prism)
  CALL FacetElements_Prism(refelem=refelem, ans=ans)

CASE (TypeElemNameOpt%Pyramid)
  CALL FacetElements_Pyramid(refelem=refelem, ans=ans)

CASE DEFAULT

END SELECT

END PROCEDURE refelem_GetFacetElements1

!----------------------------------------------------------------------------
!                                                             FacetElements
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_GetFacetElements2
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (TypeElemNameOpt%Line)
  CALL FacetElements_Line(elemType=elemType, nsd=nsd, ans=ans)

CASE (TypeElemNameOpt%Triangle)
  CALL FacetElements_Triangle(elemType=elemType, nsd=nsd, ans=ans)

CASE (TypeElemNameOpt%Quadrangle)
  CALL FacetElements_Quadrangle(elemType=elemType, nsd=nsd, ans=ans)

CASE (TypeElemNameOpt%Tetrahedron)
  CALL FacetElements_Tetrahedron(elemType=elemType, nsd=nsd, ans=ans)

CASE (TypeElemNameOpt%Hexahedron)
  CALL FacetElements_Hexahedron(elemType=elemType, nsd=nsd, ans=ans)

CASE (TypeElemNameOpt%Prism)
  CALL FacetElements_Prism(elemType=elemType, nsd=nsd, ans=ans)

CASE (TypeElemNameOpt%Pyramid)
  CALL FacetElements_Pyramid(elemType=elemType, nsd=nsd, ans=ans)

CASE DEFAULT

END SELECT

END PROCEDURE refelem_GetFacetElements2

!----------------------------------------------------------------------------
!                                                         GetFacetTopology
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_GetFacettopology
INTEGER(I4B) :: topo
topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (TypeElemNameOpt%Line)
  CALL FacetTopology_Line(elemType=elemType, nptrs=nptrs, ans=ans)

CASE (TypeElemNameOpt%Triangle)
  CALL FacetTopology_Triangle(elemType=elemType, nptrs=nptrs, ans=ans)

CASE (TypeElemNameOpt%Quadrangle)
  CALL FacetTopology_Quadrangle(elemType=elemType, nptrs=nptrs, ans=ans)

CASE (TypeElemNameOpt%Tetrahedron)
  CALL FacetTopology_Tetrahedron(elemType=elemType, nptrs=nptrs, ans=ans)

CASE (TypeElemNameOpt%Prism)
  CALL FacetTopology_Prism(elemType=elemType, nptrs=nptrs, ans=ans)

CASE (TypeElemNameOpt%Pyramid)
  CALL FacetTopology_Pyramid(elemType=elemType, nptrs=nptrs, ans=ans)

CASE (TypeElemNameOpt%Hexahedron)
  CALL FacetTopology_Hexahedron(elemType=elemType, nptrs=nptrs, ans=ans)

CASE DEFAULT

END SELECT
END PROCEDURE refelem_GetFacettopology

!----------------------------------------------------------------------------
!                                                           FaceToCellCoord_
!----------------------------------------------------------------------------

MODULE PROCEDURE FaceToCellCoord_
INTEGER(I4B) :: nsd, np, iq, ii
INTEGER(I4B) :: facecon(4, 6)
REAL(DFP) :: lam(3, 1)
CHARACTER(6) :: refTriangle0

nsd = SIZE(xij, 1)
np = SIZE(eta, 2)

nrow = 0
ncol = 0

SELECT CASE (elemTopo)

CASE (TypeElemNameOpt%Line)
  DO iq = 1, np
    DO ii = 1, nsd
      ans(ii, iq) = xij(ii, localFaceNumber)
    END DO
  END DO
  nrow = nsd
  ncol = np

CASE (TypeElemNameOpt%Triangle)
  facecon(1:2, 1:3) = FacetConnectivity_Triangle()
  CALL LineFaceToCell

CASE (TypeElemNameOpt%Quadrangle)
  facecon(1:2, 1:4) = FacetConnectivity_Quadrangle()
  CALL LineFaceToCell

CASE (TypeElemNameOpt%Tetrahedron)
  refTriangle0 = "UNIT"
  IF (PRESENT(refTriangle)) refTriangle0 = refTriangle

  facecon(1:3, 1:4) = FacetConnectivity_Tetrahedron( &
                      baseInterpol="LAGRANGE", baseContinuity="H1")

  DO iq = 1, np
    CALL BarycentricCoordTriangle_(xin=eta(1:2, iq:iq), &
                                   refTriangle=refTriangle0, ans=lam)
    DO ii = 1, nsd
      ans(ii, iq) = lam(1, 1) * xij(ii, facecon(1, localFaceNumber)) &
                    + lam(2, 1) * xij(ii, facecon(2, localFaceNumber)) &
                    + lam(3, 1) * xij(ii, facecon(3, localFaceNumber))
    END DO
  END DO
  nrow = nsd
  ncol = np

CASE (TypeElemNameOpt%Hexahedron)
  facecon(1:4, 1:6) = FacetConnectivity_Hexahedron( &
                      baseInterpol="LAGRANGE", baseContinuity="H1")

  CALL FromBiUnitQuadrangle2Quadrangle_( &
    xin=eta(1:2, 1:np), &
    x1=xij(1:nsd, facecon(1, localFaceNumber)), &
    x2=xij(1:nsd, facecon(2, localFaceNumber)), &
    x3=xij(1:nsd, facecon(3, localFaceNumber)), &
    x4=xij(1:nsd, facecon(4, localFaceNumber)), &
    ans=ans, nrow=nrow, ncol=ncol)

CASE DEFAULT
#ifdef DEBUG_VER
  CALL Errormsg(msg="No case found for elemTopo", &
                file=__FILE__, routine="FaceToCellCoord_()", &
                line=__LINE__, unitno=stderr)
#endif

END SELECT

CONTAINS

! Maps eta(1, :) on [-1, 1] to the line face of a 2D cell
SUBROUTINE LineFaceToCell
  CALL FromBiunitLine2Segment_( &
    xin=eta(1, 1:np), &
    x1=xij(1:nsd, facecon(1, localFaceNumber)), &
    x2=xij(1:nsd, facecon(2, localFaceNumber)), &
    ans=ans, nrow=nrow, ncol=ncol)
END SUBROUTINE LineFaceToCell
END PROCEDURE FaceToCellCoord_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE FacetElementMethods

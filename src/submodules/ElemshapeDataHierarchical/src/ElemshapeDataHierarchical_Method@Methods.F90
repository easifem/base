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

SUBMODULE(ElemshapeDataHierarchical_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE ElemShapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE HierarchicalPolynomialUtility, ONLY: HierarchicalDOF
USE HierarchicalPolynomialUtility, ONLY: HierarchicalEvalAll_
USE HierarchicalPolynomialUtility, ONLY: HierarchicalGradientEvalAll_
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: GetXiDimension
USE ReferenceElement_Method, ONLY: Refelem_GetFaceElemType => GetFaceElemType
USE ReferenceElement_Method, ONLY: Refelem_RefCoord_ => RefCoord_
USE SwapUtility, ONLY: SWAP_

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "ElemshapeDataHierarchical_Method@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                         ElemshapeData_InitiateHierarchical
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HierarchicalElemShapeData1
REAL(DFP), ALLOCATABLE :: points(:, :), temp(:, :, :)
INTEGER(I4B) :: nips, nns, ii, jj, kk
INTEGER(I4B), ALLOCATABLE :: cellOrient0(:), faceOrient0(:, :)
!! orientations; default +1 when the caller omits them

IF (PRESENT(cellOrient)) THEN
  cellOrient0 = cellOrient
ELSE
  cellOrient0 = [1_I4B, 1_I4B, 1_I4B]
END IF

IF (PRESENT(faceOrient)) THEN
  faceOrient0 = faceOrient
ELSE
  ALLOCATE (faceOrient0(3, 4))
  faceOrient0 = 1_I4B
END IF

nips = GetTotalQuadraturePoints(obj=quad)

nns = HierarchicalDOF(elemType=elemType, cellOrder=cellOrder, &
                      faceOrder=faceOrder, edgeOrder=edgeOrder)

CALL Elemsd_Allocate(obj=obj, nsd=nsd, xidim=xidim, nns=nns, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=obj%ws, tsize=nips)

ALLOCATE (points(GetXiDimension(quad), nips), temp(nips, nns, 3))
CALL GetQuadraturePoints_(obj=quad, points=points, nrow=ii, ncol=jj)

CALL HierarchicalEvalAll_(elemType=elemType, &
                          xij=points(1:xidim, 1:nips), &
                          ans=temp(:, :, 1), nrow=ii, ncol=jj, &
                          domainName=domainName, &
                          cellOrder=cellOrder, &
                          faceOrder=faceOrder, &
                          edgeOrder=edgeOrder, &
                          cellOrient=cellOrient0, &
                          faceOrient=faceOrient0, &
                          edgeOrient=edgeOrient)

DO CONCURRENT(ii=1:nns, jj=1:nips)
  obj%N(ii, jj) = temp(jj, ii, 1)
END DO

CALL HierarchicalGradientEvalAll_(elemType=elemType, &
                                  xij=points(1:xidim, 1:nips), &
                                  ans=temp, &
                                  dim1=ii, dim2=jj, dim3=kk, &
                                  domainName=domainName, &
                                  cellOrder=cellOrder, &
                                  faceOrder=faceOrder, &
                                  edgeOrder=edgeOrder, &
                                  cellOrient=cellOrient0, &
                                  faceOrient=faceOrient0, &
                                  edgeOrient=edgeOrient)

CALL SWAP_(a=obj%dNdXi, b=temp(1:ii, 1:jj, 1:kk), i1=2, i2=3, i3=1)

DEALLOCATE (points, temp)

END PROCEDURE obj_HierarchicalElemShapeData1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HierarchicalElemShapeData2
CALL HierarchicalElemShapeData( &
  obj=obj, quad=quad, nsd=refelem%nsd, xidim=refelem%xidimension, &
  elemType=refelem%name, refelemCoord=refelem%xij, &
  domainName=refelem%domainName, cellOrder=cellOrder, &
  faceOrder=faceOrder, edgeOrder=edgeOrder, &
  cellOrient=cellOrient, faceOrient=faceOrient, &
  edgeOrient=edgeOrient)
END PROCEDURE obj_HierarchicalElemShapeData2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HierarchicalElemShapeData3
CALL HierarchicalElemShapeData( &
  obj=obj, quad=quad, refelem=refelem, cellOrder=cellOrder, &
  faceOrder=faceOrder, edgeOrder=edgeOrder, cellOrient=cellOrient, &
  faceOrient=faceOrient, edgeOrient=edgeOrient)
END PROCEDURE obj_HierarchicalElemShapeData3

!----------------------------------------------------------------------------
!                                              HierarchicalFacetElemShapeData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_HierarchicalFacetElemShapeData1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_HierarchicalFacetElemShapeData1()"
#endif

INTEGER(I4B) :: faceElemType, faceXidim, tFaceNodes, nrow, ncol
REAL(DFP) :: faceRefelemCoord(3, 8)

CALL HierarchicalElemShapeData(obj=obj, quad=quad, nsd=nsd, xidim=xidim, &
                               elemType=elemType, refelemCoord=refelemCoord, &
                               domainName=domainName, cellOrder=cellOrder, &
                               faceOrder=faceOrder, edgeOrder=edgeOrder, &
                               cellOrient=cellOrient, faceOrient=faceOrient, &
                               edgeOrient=edgeOrient)

CALL Refelem_GetFaceElemType(elemType=elemType, &
                             localFaceNumber=localFaceNumber, &
                             faceElemType=faceElemType, &
                             tFaceNodes=tFaceNodes)

CALL Refelem_RefCoord_(elemType=faceElemType, refElem=domainName, &
                       ans=faceRefelemCoord, nrow=nrow, ncol=ncol)

#ifdef DEBUG_VER
CALL AssertError1(math%no, myName, &
                  modName, __LINE__, &
                  "This is routine is under development")
#endif

faceXidim = xidim - 1
CALL HierarchicalElemShapeData( &
  obj=facetElemsd, quad=facetQuad, nsd=nsd, xidim=faceXidim, &
  elemType=faceElemType, refelemCoord=faceRefelemCoord(1:nrow, 1:ncol), &
  domainName=domainName, cellOrder=faceOrder(:, localFaceNumber))

END PROCEDURE obj_HierarchicalFacetElemShapeData1

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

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

SUBMODULE(ElemshapeDataOrthogonal_Method) Methods
USE ElemShapeData_Method, ONLY: Elemsd_Allocate => ALLOCATE
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll_
USE OrthogonalPolynomialUtility, ONLY: OrthogonalGradientEvalAll_
USE QuadraturePoint_Method, ONLY: GetQuadraturePoints_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE QuadraturePoint_Method, ONLY: GetXiDimension
USE SwapUtility, ONLY: SWAP_
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                 obj_OrthogonalElemShapeData1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_OrthogonalElemShapeData1
REAL(DFP), ALLOCATABLE :: points(:, :), temp(:, :, :)
INTEGER(I4B) :: nips, nns, ii, jj, kk

! CALL DEALLOCATE (obj)

nips = GetTotalQuadraturePoints(obj=quad)

nns = LagrangeDOF(elemType=elemType, order=order)

CALL Elemsd_Allocate(obj=obj, nsd=nsd, xidim=xidim, nns=nns, nips=nips)

CALL GetQuadratureWeights_(obj=quad, weights=obj%ws, tsize=nips)

ALLOCATE (points(GetXiDimension(quad), nips), temp(nips, nns, 3))
CALL GetQuadraturePoints_(obj=quad, points=points, nrow=ii, ncol=jj)

CALL OrthogonalEvalAll_(elemType=elemType, xij=points(1:xidim, 1:nips), &
                        ans=temp(:, :, 1), nrow=ii, ncol=jj, &
                        domainName=domainName, order=order, &
                        basisType=basisType, alpha=alpha, beta=beta, &
                        lambda=lambda)

DO CONCURRENT(ii=1:nns, jj=1:nips)
  obj%N(ii, jj) = temp(jj, ii, 1)
END DO

CALL OrthogonalGradientEvalAll_(elemType=elemType, &
                                xij=points(1:xidim, 1:nips), ans=temp, &
                                dim1=ii, dim2=jj, dim3=kk, &
                                domainName=domainName, order=order, &
                                basisType=basisType, alpha=alpha, beta=beta, &
                                lambda=lambda)

CALL SWAP_(a=obj%dNdXi, b=temp(1:ii, 1:jj, 1:kk), i1=2, i2=3, i3=1)
! CALL SWAP_(a=obj%dNdXi, b=temp(1:ii, 1:jj, 1:jj), i1=3, i2=1, i3=2)

DEALLOCATE (points, temp)
END PROCEDURE obj_OrthogonalElemShapeData1

!----------------------------------------------------------------------------
!                                                 obj_OrthogonalElemShapeData2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_OrthogonalElemShapeData2
CALL obj_OrthogonalElemShapeData1(obj=obj, quad=quad, nsd=refelem%nsd, &
                              xidim=refelem%xidimension, &
                              elemType=refelem%name, &
                              refelemCoord=refelem%xij, &
                              domainName=refelem%domainName, order=order, &
                              basisType=basisType, &
                              alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE obj_OrthogonalElemShapeData2

!----------------------------------------------------------------------------
!                                                 obj_OrthogonalElemShapeData3
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_OrthogonalElemShapeData3
CALL obj_OrthogonalElemShapeData2(obj=obj, quad=quad, refelem=refelem, &
                              order=order, basisType=basisType, alpha=alpha, &
                              beta=beta, lambda=lambda)
END PROCEDURE obj_OrthogonalElemShapeData3

END SUBMODULE Methods

! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(QuadraturePoint_Method) FacetQuadratureMethods
USE BaseType, ONLY: elem => TypeElemNameOpt
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: FaceToCellCoord_
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                     InitiateFacetQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetQuadrature1
CALL InitiateFacetQuadrature( &
  obj=obj, facetQuad=facetQuad, localFaceNumber=localFaceNumber, &
  elemType=elemtype, domainName=domainname, p=order, q=order, r=order, &
  quadratureType1=quadratureType, quadratureType2=quadratureType, &
  quadratureType3=quadratureType, alpha1=alpha, beta1=beta, lambda1=lambda, &
  alpha2=alpha, beta2=beta, lambda2=lambda, alpha3=alpha, beta3=beta, &
  lambda3=lambda, xij=xij)
END PROCEDURE obj_InitiateFacetQuadrature1

!----------------------------------------------------------------------------
!                                                     InitiateFacetQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetQuadrature2
CALL InitiateFacetQuadrature(obj=obj, facetQuad=facetQuad, &
                             localFaceNumber=localFaceNumber, &
                             elemType=elemtype, domainName=domainName, &
                             nipsx=nips, nipsy=nips, nipsz=nips, &
                             quadratureType1=quadratureType, &
                             quadratureType2=quadratureType, &
                             quadratureType3=quadratureType, &
                             alpha1=alpha, beta1=beta, lambda1=lambda, &
                             alpha2=alpha, beta2=beta, lambda2=lambda, &
                             alpha3=alpha, beta3=beta, lambda3=lambda, &
                             xij=xij)
END PROCEDURE obj_InitiateFacetQuadrature2

!----------------------------------------------------------------------------
!                                                     InitiateFacetQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetQuadrature3
INTEGER(I4B) :: nipsx(1), nipsy(1), nipsz(1)

nipsx(1) = QuadratureNumber_Line(order=p, quadtype=quadratureType1)
nipsy(1) = QuadratureNumber_Line(order=q, quadtype=quadratureType2)
nipsz(1) = QuadratureNumber_Line(order=r, quadtype=quadratureType3)

CALL obj_InitiateFacetQuadrature4( &
  obj=obj, facetQuad=facetQuad, localFaceNumber=localFaceNumber, &
  elemType=elemType, domainName=domainName, nipsx=nipsx, nipsy=nipsy, &
  nipsz=nipsz, quadratureType1=quadratureType1, &
  quadratureType2=quadratureType2, quadratureType3=quadratureType3, &
  alpha1=alpha1, beta1=beta1, lambda1=lambda1, alpha2=alpha2, &
  beta2=beta2, lambda2=lambda2, alpha3=alpha3, beta3=beta3, &
  lambda3=lambda3, xij=xij)
END PROCEDURE obj_InitiateFacetQuadrature3

!----------------------------------------------------------------------------
!                                                     InitiateFacetQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_InitiateFacetQuadrature4
INTEGER(I4B) :: topo, nrow, ncol, nsd

topo = ElementTopology(elemType)

SELECT CASE (topo)

CASE (elem%triangle, elem%quadrangle)

  nsd = SIZE(xij, 1)
  ncol = nipsx(1)

  CALL Initiate(obj=obj, txi=nsd, tpoints=ncol)
  CALL Initiate(obj=facetQuad, txi=1_I4B, tpoints=ncol)

  ! Get quadrature points on [-1, 1]
  CALL QuadraturePoint_Line_(nips=nipsx, &
                             quadType=quadratureType1, &
                             layout="INCREASING", &
                             alpha=alpha1, &
                             beta=beta1, &
                             lambda=lambda1, &
                             ans=facetQuad%points, &
                             nrow=nrow, ncol=ncol)

  ! Map quadrature points from [-1, 1] to the face of the cell
  CALL FaceToCellCoord_(elemTopo=topo, &
                        localFaceNumber=localFaceNumber, &
                        xij=xij, &
                        eta=facetQuad%points(1:1, 1:obj%ncol), &
                        ans=obj%points, &
                        nrow=nrow, ncol=ncol)

  CALL GetQuadratureWeights_(obj=facetQuad, &
                             weights=obj%points(obj%nrow, 1:obj%ncol), &
                             tsize=ncol)

CASE DEFAULT
#ifdef DEBUG_VER
  CALL Errormsg(msg="No case found for give topo", &
                file=__FILE__, routine="obj_InitiateFacetQuadrature4()", &
                line=__LINE__, unitno=stderr)
  STOP
#endif

END SELECT
END PROCEDURE obj_InitiateFacetQuadrature4

!----------------------------------------------------------------------------
!                                                            Include Error
!----------------------------------------------------------------------------

END SUBMODULE FacetQuadratureMethods

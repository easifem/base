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

SUBMODULE(ElemshapeData_SetMethods) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE InvUtility, ONLY: Det, Inv
USE MatmulUtility, ONLY: MyMatmul => Matmul
USE ProductUtility, ONLY: OuterProd, VectorProduct
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                               SetThickness
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetThickness
INTEGER(I4B) :: valNNS

valNNS = MIN(SIZE(val), SIZE(N, 1))
obj%thickness(1:obj%nips) = MATMUL(val(1:valNNS), &
                                   N(1:valNNS, 1:obj%nips))
END PROCEDURE elemsd_SetThickness

!----------------------------------------------------------------------------
!                                                               SetThickness
!----------------------------------------------------------------------------

MODULE PROCEDURE stsd_SetThickness
INTEGER(I4B) :: valNNT

valNNT = MIN(SIZE(val, 2), SIZE(T))
CALL SetThickness(obj=obj, val=MATMUL(val(:, 1:valNNT), T(1:valNNT)), N=N)
END PROCEDURE stsd_SetThickness

!----------------------------------------------------------------------------
!                                                        SetBarycentricCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetBarycentricCoord
INTEGER(I4B) :: valNNS

valNNS = MIN(SIZE(val, 2), SIZE(N, 1))
obj%coord(1:obj%nsd, 1:obj%nips) = MATMUL(val(1:obj%nsd, 1:valNNS), &
                                          N(1:valNNS, 1:obj%nips))
END PROCEDURE elemsd_SetBarycentricCoord

!----------------------------------------------------------------------------
!                                                        SetBarycentricCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE stsd_SetBarycentricCoord
! TODO: Improve this function by removing the temporary variable
! It is better to store a temporary variable in obj itself
CALL SetBarycentricCoord(obj=obj, val=MyMatmul(val, T), N=N)
END PROCEDURE stsd_SetBarycentricCoord

!----------------------------------------------------------------------------
!                                                                      SetJs
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetJs
CALL SetJs(js=obj%js, jacobian=obj%jacobian, nsd=obj%nsd, xidim=obj%xidim, &
           nips=obj%nips)
END PROCEDURE elemsd_SetJs

!----------------------------------------------------------------------------
!                                                             elemsd_SetJs2
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetJs2
! Define internal variable
INTEGER(I4B) :: ips, caseid

REAL(DFP) :: aa, bb, ab

caseid = xidim

IF (nsd .EQ. xidim) THEN
  caseid = 3
END IF

! a point has no Jacobian, its measure is one
IF (xidim .EQ. 0) caseid = 0

SELECT CASE (caseid)

CASE (0)
  js(1:nips) = math%one

CASE (1)
  DO ips = 1, nips
    js(ips) = NORM2(jacobian(1:nsd, 1, ips))
  END DO

CASE (2)

  DO ips = 1, nips
    aa = DOT_PRODUCT(jacobian(1:nsd, 1, ips), &
                     jacobian(1:nsd, 1, ips))
    bb = DOT_PRODUCT(jacobian(1:nsd, 2, ips), &
                     jacobian(1:nsd, 2, ips))
    ab = DOT_PRODUCT(jacobian(1:nsd, 1, ips), &
                     jacobian(1:nsd, 2, ips))
    js(ips) = SQRT(aa * bb - ab * ab)
  END DO

CASE (3)

  DO ips = 1, nips
    js(ips) = Det(jacobian(1:nsd, 1:xidim, ips))
  END DO

CASE DEFAULT

END SELECT
END PROCEDURE elemsd_SetJs2

!----------------------------------------------------------------------------
!                                                                  SetdNdXt
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetdNdXt
CALL SetdNdXt(obj%dNdXt, obj%dNdXi, obj%jacobian, obj%xidim, obj%nsd, &
              obj%nips, obj%nns)
END PROCEDURE elemsd_SetdNdXt

!----------------------------------------------------------------------------
!                                                                  SetdNdXt2
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetdNdXt2
INTEGER(I4B) :: ips
REAL(DFP) :: invJacobian(3, 3)
LOGICAL(LGT) :: abool

abool = nsd .NE. xidim

IF (abool) THEN
  dNdXt(1:nns, 1:nsd, 1:nips) = math%zero
  RETURN
END IF

DO ips = 1, nips
  CALL Inv(InvA=invJacobian, A=jacobian(1:nsd, 1:nsd, ips))

  dNdXt(1:nns, 1:nsd, ips) = MATMUL(dNdXi(1:nns, 1:nsd, ips), &
                                    invJacobian(1:nsd, 1:nsd))
END DO
END PROCEDURE elemsd_SetdNdXt2

!----------------------------------------------------------------------------
!                                                               SetJacobian
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetJacobian
INTEGER(I4B) :: valNNS, minNNS, ips

valNNS = SIZE(val, 2)
minNNS = MIN(valNNS, obj%nns)

DO ips = 1, obj%nips
  obj%jacobian(1:obj%nsd, 1:obj%xidim, ips) = MATMUL( &
                                              val(1:obj%nsd, 1:minNNS), &
                                              dNdXi(1:minNNS, &
                                                    1:obj%xidim, ips))
END DO
END PROCEDURE elemsd_SetJacobian

!----------------------------------------------------------------------------
!                                                                 SetJacobian
!----------------------------------------------------------------------------

MODULE PROCEDURE stsd_SetJacobian
obj%jacobian(1:obj%nsd, 1:obj%xidim, 1:obj%nips) = &
  MyMatmul(MyMatmul(val(1:obj%nsd, :, :), T), &
           dNdXi(:, 1:obj%xidim, 1:obj%nips))
END PROCEDURE stsd_SetJacobian

!----------------------------------------------------------------------------
!                                                                 SetdNTdt
!----------------------------------------------------------------------------

MODULE PROCEDURE stsd_SetdNTdt
REAL(DFP), ALLOCATABLE :: v(:, :), mat2(:, :)
REAL(DFP) :: areal

INTEGER(I4B) :: ip, tsize

! get mesh velocity at space integration points

! CALL Reallocate(obj%dNTdt, obj%nns, obj%nnt, obj%nips)
areal = 1.0_DFP / obj%jt

tsize = MAX(obj%nns, obj%nips)
ALLOCATE (v(3, tsize), mat2(obj%nns, obj%nnt))

v(1:obj%nsd, 1:obj%nns) = MyMatmul(val(1:obj%nsd, 1:obj%nns, :), &
                                   obj%dTdTheta(1:obj%nnt))
v(1:obj%nsd, 1:obj%nns) = v(1:obj%nsd, 1:obj%nns) * areal
v(1:obj%nsd, 1:obj%nips) = MATMUL(v(1:obj%nsd, 1:obj%nns), &
                                  obj%N(1:obj%nns, 1:obj%nips))

DO ip = 1, obj%nips
  mat2(1:obj%nns, 1:obj%nnt) = OUTERPROD(obj%N(1:obj%nns, ip), &
                                         obj%dTdTheta(1:obj%nnt))
  mat2 = mat2 * areal

  obj%dNTdt(1:obj%nns, 1:obj%nnt, ip) = mat2 - &
                                        MyMatmul(obj%dNTdXt(1:obj%nns, &
                                                            1:obj%nnt, &
                                                            1:obj%nsd, ip), &
                                                 v(1:obj%nsd, ip))

END DO

DEALLOCATE (v, mat2)

END PROCEDURE stsd_SetdNTdt

!----------------------------------------------------------------------------
!                                                                 SetdNTdXt
!----------------------------------------------------------------------------

MODULE PROCEDURE stsd_SetdNTdXt
REAL(DFP) :: Q(3, 3), temp(obj%nns, obj%nsd)
INTEGER(I4B) :: ip, j

! isExpand keeps an array that is larger than the stored data
CALL Reallocate(obj%dNTdXt, obj%nns, obj%nnt, obj%nsd, obj%nips, &
                isExpand=math%yes)

IF (obj%xidim .NE. obj%nsd) THEN
  RETURN
END IF

DO ip = 1, obj%nips

  CALL INV(A=obj%jacobian(1:obj%nsd, 1:obj%xidim, ip), &
           INVA=Q(1:obj%nsd, 1:obj%nsd))

  temp = MATMUL(obj%dNdXi(1:obj%nns, 1:obj%xidim, ip), &
                Q(1:obj%nsd, 1:obj%nsd))

  DO j = 1, obj%nsd
    obj%dNTdXt(1:obj%nns, 1:obj%nnt, j, ip) = OUTERPROD(temp(1:obj%nns, j), &
                                                        obj%T(1:obj%nnt))
  END DO

END DO

END PROCEDURE stsd_SetdNTdXt

!----------------------------------------------------------------------------
!                                                                   SetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_Set1
CALL SetJacobian(obj=obj, val=val, dNdXi=dNdXi)
CALL SetJs(obj=obj)
CALL SetdNdXt(obj=obj)
CALL SetBarycentricCoord(obj=obj, val=val, N=N)
END PROCEDURE elemsd_Set1

!----------------------------------------------------------------------------
!                                                                   SetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_Set2
REAL(DFP) :: outward(3), tangent(3)
INTEGER(I4B) :: ips, nsd, minNNS

CALL elemsd_Set1(obj=cellobj, val=cellval, N=cellN, dNdXi=celldNdXi)

CALL SetJacobian(obj=facetobj, val=facetval, dNdXi=facetdNdXi)
CALL SetJs(obj=facetobj)
CALL SetBarycentricCoord(obj=facetobj, val=facetval, N=facetN)
CALL SetNormal(obj=facetobj)

! The normal of an end point of a line is the unit tangent of the line.
! It points away from the center of the cell.
IF (facetobj%xidim .EQ. 0 .AND. cellobj%xidim .EQ. 1) THEN
  nsd = cellobj%nsd
  minNNS = MIN(SIZE(cellval, 2), SIZE(cellN, 1))

  outward(1:nsd) = facetval(1:nsd, 1) &
                   - SUM(cellval(1:nsd, 1:minNNS), dim=2) / REAL(minNNS, DFP)

  DO ips = 1, facetobj%nips
    tangent(1:nsd) = cellobj%jacobian(1:nsd, 1, ips)
    tangent(1:nsd) = tangent(1:nsd) / NORM2(tangent(1:nsd))
    facetobj%normal(1:nsd, ips) = &
      SIGN(math%one, DOT_PRODUCT(tangent(1:nsd), outward(1:nsd))) &
      * tangent(1:nsd)
  END DO
END IF

! gradient depends upon all nodes of the element
! therefore the SIZE( dNdXt, 1 ) = NNS of cell
! CALL Reallocate( facetobj%dNdXt, SHAPE( cellobj%dNdXt) )
! facetobj%dNdXt(1:facetobj%nns, 1:facetobj%nsd, 1:facetobj%nips) = &
!   cellobj%dNdXt(1:cellobj%nns, 1:cellobj%nsd, 1:cellobj%nips)

! I am copying normal Js from facet to cell
! In this way, we can use cellobj to construct the element matrix
cellobj%normal(1:cellobj%nsd, 1:cellobj%nips) = &
  facetobj%normal(1:facetobj%nsd, 1:facetobj%nips)

cellobj%Js(1:cellobj%nips) = facetobj%Js(1:facetobj%nips)
cellobj%Ws(1:cellobj%nips) = facetobj%Ws(1:facetobj%nips)
END PROCEDURE elemsd_Set2

!----------------------------------------------------------------------------
!                                                                   SetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_Set3
CALL Set( &
  facetobj=masterFacetObj, cellobj=masterCellObj, cellVal=masterCellVal, &
  cellN=masterCellN, celldNdXi=masterCelldNdXi, facetN=masterFacetN, &
  facetdNdXi=masterFacetdNdXi, facetval=masterFacetVal)

CALL Set( &
  facetobj=slaveFacetObj, cellobj=slaveCellObj, cellVal=slaveCellVal, &
  cellN=slaveCellN, celldNdXi=slaveCelldNdXi, facetN=slaveFacetN, &
  facetdNdXi=slaveFacetdNdXi, facetVal=slaveFacetVal)
END PROCEDURE elemsd_Set3

!----------------------------------------------------------------------------
!                                                                   SetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE stelemsd_Set1
CALL SetJacobian(obj=obj, val=val, dNdXi=dNdXi, T=T)
CALL SetJs(obj=obj)
CALL SetdNdXt(obj=obj)
CALL SetBarycentricCoord(obj=obj, val=val, N=N, T=T)
CALL SetdNTdXt(obj=obj)
CALL SetdNTdt(obj=obj, val=val)
END PROCEDURE stelemsd_Set1

!----------------------------------------------------------------------------
!                                                                 SetNormal
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_SetNormal
REAL(DFP) :: vec(3, 3)
INTEGER(I4B) :: i, xidim, nsd

vec = 0.0_DFP
vec(3, 2) = 1.0_DFP

xidim = obj%xidim

nsd = obj%nsd

DO i = 1, obj%nips

  vec(1:nsd, 1:xidim) = obj%jacobian(1:nsd, 1:xidim, i)
  obj%normal(1:3, i) = &
    VectorProduct(vec(:, 1), vec(:, 2)) / obj%js(i)

END DO
END PROCEDURE elemsd_SetNormal

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

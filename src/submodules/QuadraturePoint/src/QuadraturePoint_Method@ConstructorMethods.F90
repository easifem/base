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

! summary:  Constructor methods for [[QuadraturePoint_]]

SUBMODULE(QuadraturePoint_Method) ConstructorMethods
USE GlobalData, ONLY: stderr

USE ErrorHandling, ONLY: ErrorMsg

USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar, &
                                    InterpolationPoint_ToInteger, &
                                    InterpolationPoint_ToString

USE ReallocateUtility, ONLY: Reallocate

USE ReferenceElement_Method, ONLY: ElementTopology, &
                                   XiDimension

USE LineInterpolationUtility, ONLY: QuadratureNumber_Line, &
                                    QuadraturePoint_Line_
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle_, &
                                        QuadratureNumber_Triangle

USE QuadrangleInterpolationUtility, ONLY: QuadraturePoint_Quadrangle_, &
                                          QuadratureNumber_Quadrangle

USE TetrahedronInterpolationUtility, ONLY: QuadraturePoint_Tetrahedron_, &
                                           QuadratureNumber_Tetrahedron

USE HexahedronInterpolationUtility, ONLY: QuadraturePoint_Hexahedron_, &
                                          QuadratureNumber_Hexahedron

USE PrismInterpolationUtility, ONLY: QuadraturePoint_Prism_, &
                                     QuadratureNumber_Prism

USE PyramidInterpolationUtility, ONLY: QuadraturePoint_Pyramid_, &
                                       QuadratureNumber_Pyramid

USE BaseType, ONLY: elem => TypeElemNameOpt

USE StringUtility, ONLY: UpperCase

IMPLICIT NONE

REAL(DFP), PARAMETER :: xijUnitLine(1, 2) = &
                        RESHAPE([0.0_DFP, 1.0_DFP], [1, 2])
!! nodal coordinates of the unit line [0, 1]

CONTAINS

!----------------------------------------------------------------------------
!                                                  QuadraturePointIDToName
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePointIDToName
ans = InterpolationPoint_ToString(name=name, isUpper=isUpper)
END PROCEDURE QuadraturePointIDToName

!----------------------------------------------------------------------------
!                                                  QuadraturePointIDToName
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_ToChar
ans = InterpolationPoint_ToChar(name=name, isUpper=isUpper)
END PROCEDURE QuadraturePoint_ToChar

!----------------------------------------------------------------------------
!                                                  QuadraturePointNameToID
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePointNameToID
ans = InterpolationPoint_ToInteger(name)
END PROCEDURE QuadraturePointNameToID

!----------------------------------------------------------------------------
!                                                            QuadraturePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE quad_Constructor1
obj%points = points
obj%tXi = SIZE(points, 1) - 1
END PROCEDURE quad_Constructor1

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE quad_Constructor_1
ALLOCATE (obj)
obj%points = points
obj%tXi = SIZE(points, 1) - 1
END PROCEDURE quad_Constructor_1

!----------------------------------------------------------------------------
!                                                            Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE quad_Deallocate
IF (ALLOCATED(obj%points)) DEALLOCATE (obj%points)
obj%tXi = 0
END PROCEDURE quad_Deallocate

!----------------------------------------------------------------------------
!                                                                      Copy
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Copy
INTEGER(I4B) :: s(2)
LOGICAL(LGT) :: isok

obj%txi = obj2%txi
isok = ALLOCATED(obj2%points)

IF (isok) THEN
  s = SHAPE(obj2%points)
  CALL Reallocate(obj%points, s(1), s(2))
  obj%points(1:s(1), 1:s(2)) = obj2%points(1:s(1), 1:s(2))
ELSE
  IF (ALLOCATED(obj%points)) DEALLOCATE (obj%points)
END IF
END PROCEDURE obj_Copy

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
INTEGER(I4B) :: nrow, ncol

nrow = SIZE(points, 1)
ncol = SIZE(points, 2)

CALL Reallocate(obj%points, nrow, ncol)

obj%points(1:nrow, 1:ncol) = points
obj%tXi = nrow - 1
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
obj%tXi = tXi
CALL Reallocate(obj%points, tXi + 1, tpoints)
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
INTEGER(I4B) :: quadType

quadType = QuadraturePointNameToId(quadratureType)

! An unknown name gives -1; QuadraturePointNameToId prints the error
IF (quadType .LT. 0) THEN
  CALL ErrorMsg(msg="unknown quadratureType "//TRIM(quadratureType)// &
                "; obj is empty", file=__FILE__, &
                routine="obj_Initiate3()", line=__LINE__, unitno=stderr)
  CALL quad_Deallocate(obj)
  RETURN
END IF

CALL Initiate(obj=obj, refElem=refElem, order=order, &
              quadratureType=quadType, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate4
INTEGER(I4B) :: quadType
quadType = QuadraturePointNameToId(quadratureType)

! An unknown name gives -1; QuadraturePointNameToId prints the error
IF (quadType .LT. 0) THEN
  CALL ErrorMsg(msg="unknown quadratureType "//TRIM(quadratureType)// &
                "; obj is empty", file=__FILE__, &
                routine="obj_Initiate4()", line=__LINE__, unitno=stderr)
  CALL quad_Deallocate(obj)
  RETURN
END IF

CALL Initiate(obj=obj, refElem=refElem, nips=nips, &
              quadratureType=quadType, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE obj_Initiate4

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate5
CALL obj_Initiate9(obj=obj, &
                   elemType=refelem%name, &
                   domainName=refelem%domainName, &
                   order=order, &
                   quadratureType=quadratureType, &
                   alpha=alpha, &
                   beta=beta, &
                   lambda=lambda, &
                   xij=refelem%xij)
END PROCEDURE obj_Initiate5

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate6
CALL obj_Initiate10(obj=obj, &
                    elemType=refelem%name, &
                    domainName=refelem%domainName, &
                    nips=nips, &
                    quadratureType=quadratureType, &
                    alpha=alpha, &
                    beta=beta, &
                    lambda=lambda, &
                    xij=refelem%xij)
END PROCEDURE obj_Initiate6

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate7
CALL obj_Initiate11(obj=obj, &
                    elemType=refelem%name, &
                    domainName=refelem%domainName, &
                    p=p, q=q, r=r, &
                    quadratureType1=quadratureType1, &
                    quadratureType2=quadratureType2, &
                    quadratureType3=quadratureType3, &
                    alpha1=alpha1, &
                    beta1=beta1, &
                    lambda1=lambda1, &
                    alpha2=alpha2, &
                    beta2=beta2, &
                    lambda2=lambda2, &
                    alpha3=alpha3, &
                    beta3=beta3, &
                    lambda3=lambda3, &
                    xij=refelem%xij)
END PROCEDURE obj_Initiate7

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate8
CALL obj_Initiate12(obj=obj, &
                    elemType=refelem%name, &
                    domainName=refelem%domainName, &
                    nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                    quadratureType1=quadratureType1, &
                    quadratureType2=quadratureType2, &
                    quadratureType3=quadratureType3, &
                    alpha1=alpha1, &
                    beta1=beta1, &
                    lambda1=lambda1, &
                    alpha2=alpha2, &
                    beta2=beta2, &
                    lambda2=lambda2, &
                    alpha3=alpha3, &
                    beta3=beta3, &
                    lambda3=lambda3, &
                    xij=refelem%xij)
END PROCEDURE obj_Initiate8

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate9
CALL obj_Initiate11(obj=obj, elemType=elemtype, domainName=domainname, &
                    p=order, q=order, r=order, &
                    quadratureType1=quadratureType, &
                    quadratureType2=quadratureType, &
                    quadratureType3=quadratureType, &
                    alpha1=alpha, beta1=beta, lambda1=lambda, &
                    alpha2=alpha, beta2=beta, lambda2=lambda, &
                    alpha3=alpha, beta3=beta, lambda3=lambda, &
                    xij=xij)
END PROCEDURE obj_Initiate9

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate10
CALL obj_Initiate12(obj=obj, elemType=elemtype, domainName=domainName, &
                    nipsx=nips, nipsy=nips, nipsz=nips, &
                    quadratureType1=quadratureType, &
                    quadratureType2=quadratureType, &
                    quadratureType3=quadratureType, &
                    alpha1=alpha, beta1=beta, lambda1=lambda, &
                    alpha2=alpha, beta2=beta, lambda2=lambda, &
                    alpha3=alpha, beta3=beta, lambda3=lambda, &
                    xij=xij)
END PROCEDURE obj_Initiate10

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate11
INTEGER(I4B) :: topo, nrow, ncol, ii, nipsx(1), nipsy(1), nipsz(1)
LOGICAL(LGT) :: isok

topo = ElementTopology(elemType)

ii = XiDimension(elemType)

isok = PRESENT(xij)
IF (isok) THEN
  nrow = MAX(SIZE(xij, 1), ii)
ELSE
  nrow = ii
END IF

nrow = nrow + 1

SELECT CASE (topo)

CASE (elem%line)

  nipsx(1) = QuadratureNumber_Line(order=p, quadtype=quadratureType1)
  ncol = nipsx(1)
  CALL Reallocate(obj%points, nrow, ncol)

  ! QuadraturePoint_Line_ has no domainName, without xij it uses [-1, 1]
  isok = .NOT. PRESENT(xij) .AND. UpperCase(domainName(1:1)) .EQ. "U"
  IF (isok) THEN
    CALL QuadraturePoint_Line_(nips=nipsx, quadType=quadratureType1, &
                               layout="INCREASING", xij=xijUnitLine, &
                               alpha=alpha1, beta=beta1, lambda=lambda1, &
                               ans=obj%points, nrow=nrow, ncol=ncol)
  ELSE
    CALL QuadraturePoint_Line_(nips=nipsx, quadType=quadratureType1, &
                               layout="INCREASING", xij=xij, alpha=alpha1, &
                               beta=beta1, lambda=lambda1, ans=obj%points, &
                               nrow=nrow, ncol=ncol)
  END IF

CASE (elem%triangle)

  ! The rule must come from the order, because the tensor product rules of
  ! the high orders have no form that takes the total number of points
  ncol = QuadratureNumber_Triangle(order=p, quadtype=quadratureType1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Triangle_(order=p, quadType=quadratureType1, &
                                 refTriangle=domainName, xij=xij, &
                                 ans=obj%points, nrow=nrow, ncol=ncol)

CASE (elem%quadrangle)

  nipsx(1) = QuadratureNumber_Line(order=p, quadtype=quadratureType1)
  nipsy(1) = QuadratureNumber_Line(order=q, quadtype=quadratureType2)
  ncol = nipsx(1) * nipsy(1)

  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Quadrangle_(nipsx=nipsx, nipsy=nipsy, &
                                   quadType1=quadratureType1, &
                                   quadType2=quadratureType2, &
                                   refQuadrangle=domainName, &
                                   xij=xij, &
                                   alpha1=alpha1, &
                                   beta1=beta1, &
                                   lambda1=lambda1, &
                                   alpha2=alpha2, &
                                   beta2=beta2, &
                                   lambda2=lambda2, &
                                   ans=obj%points, &
                                   nrow=nrow, &
                                   ncol=ncol)

CASE (elem%tetrahedron)

  ! The rule must come from the order, as for the triangle
  ncol = QuadratureNumber_Tetrahedron(order=p, quadtype=quadratureType1)

  CALL Reallocate(obj%points, nrow, ncol)

  CALL QuadraturePoint_Tetrahedron_(order=p, quadType=quadratureType1, &
                                    refTetrahedron=domainName, &
                                    xij=xij, &
                                    ans=obj%points, &
                                    nrow=nrow, &
                                    ncol=ncol)

CASE (elem%hexahedron)

  nipsx(1) = QuadratureNumber_Line(order=p, quadtype=quadratureType1)
  nipsy(1) = QuadratureNumber_Line(order=q, quadtype=quadratureType2)
  nipsz(1) = QuadratureNumber_Line(order=r, quadtype=quadratureType3)

  ncol = nipsx(1) * nipsy(1) * nipsz(1)

  CALL Reallocate(obj%points, nrow, ncol)

  CALL QuadraturePoint_Hexahedron_(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                                   quadType1=quadratureType1, &
                                   quadType2=quadratureType2, &
                                   quadType3=quadratureType3, &
                                   refHexahedron=domainName, xij=xij, &
                                   alpha1=alpha1, &
                                   beta1=beta1, &
                                   lambda1=lambda1, &
                                   alpha2=alpha2, &
                                   beta2=beta2, &
                                   lambda2=lambda2, &
                                   alpha3=alpha3, &
                                   beta3=beta3, &
                                   lambda3=lambda3, &
                                   ans=obj%points, &
                                   nrow=nrow, &
                                   ncol=ncol)

CASE (elem%prism)

  ! p and type 1 belong to the triangle, r and type 3 to the z direction
  ncol = QuadratureNumber_Prism(orderxy=p, orderz=r, &
                                quadType1=quadratureType1, &
                                quadType2=quadratureType3)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Prism_(orderxy=p, orderz=r, &
                              quadType1=quadratureType1, &
                              quadType2=quadratureType3, &
                              refPrism=domainName, xij=xij, &
                              alpha=alpha3, beta=beta3, lambda=lambda3, &
                              ans=obj%points, nrow=nrow, ncol=ncol)

CASE (elem%pyramid)

  ! z always uses a Gauss-Jacobi rule, so type 3 is not used
  ncol = QuadratureNumber_Pyramid(p=p, q=q, r=r, &
                                  quadType1=quadratureType1, &
                                  quadType2=quadratureType2)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Pyramid_(p=p, q=q, r=r, &
                                quadType1=quadratureType1, &
                                quadType2=quadratureType2, &
                                refPyramid=domainName, xij=xij, &
                                alpha1=alpha1, beta1=beta1, &
                                lambda1=lambda1, alpha2=alpha2, &
                                beta2=beta2, lambda2=lambda2, &
                                ans=obj%points, nrow=nrow, ncol=ncol)

CASE DEFAULT
  CALL quad_Deallocate(obj)

#ifdef DEBUG_VER
  CALL Errormsg(msg="No case found for given topo", &
                file=__FILE__, routine="obj_Initiate11()", &
                line=__LINE__, unitno=stderr)
  STOP
#endif

  RETURN

END SELECT

obj%txi = SIZE(obj%points, 1) - 1
END PROCEDURE obj_Initiate11

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate12
INTEGER(I4B) :: topo, nrow, ncol, ii
LOGICAL(LGT) :: isok

topo = ElementTopology(elemType)

ii = XiDimension(elemType)

isok = PRESENT(xij)
IF (isok) THEN
  nrow = MAX(SIZE(xij, 1), ii)
ELSE
  nrow = ii
END IF

nrow = nrow + 1

SELECT CASE (topo)

CASE (elem%line)

  ncol = nipsx(1)
  CALL Reallocate(obj%points, nrow, ncol)

  ! QuadraturePoint_Line_ has no domainName, without xij it uses [-1, 1]
  isok = .NOT. PRESENT(xij) .AND. UpperCase(domainName(1:1)) .EQ. "U"
  IF (isok) THEN
    CALL QuadraturePoint_Line_(nips=nipsx, quadType=quadratureType1, &
                               layout="INCREASING", xij=xijUnitLine, &
                               alpha=alpha1, beta=beta1, lambda=lambda1, &
                               ans=obj%points, nrow=nrow, ncol=ncol)
  ELSE
    CALL QuadraturePoint_Line_(nips=nipsx, quadType=quadratureType1, &
                               layout="INCREASING", xij=xij, alpha=alpha1, &
                               beta=beta1, lambda=lambda1, ans=obj%points, &
                               nrow=nrow, ncol=ncol)
  END IF

CASE (elem%triangle)

  ncol = nipsx(1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Triangle_(nips=nipsx, quadType=quadratureType1, &
                                 refTriangle=domainName, &
                                 xij=xij, &
                                 ans=obj%points, &
                                 nrow=nrow, &
                                 ncol=ncol)

CASE (elem%quadrangle)

  ncol = nipsx(1) * nipsy(1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Quadrangle_(nipsx=nipsx, nipsy=nipsy, &
                                   quadType1=quadratureType1, &
                                   quadType2=quadratureType2, &
                                   refQuadrangle=domainName, &
                                   xij=xij, alpha1=alpha1, beta1=beta1, &
                                   lambda1=lambda1, alpha2=alpha2, &
                                   beta2=beta2, lambda2=lambda2, &
                                   ans=obj%points, nrow=nrow, ncol=ncol)

CASE (elem%tetrahedron)

  ncol = nipsx(1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Tetrahedron_(nips=nipsx, quadType=quadratureType1, &
                                    refTetrahedron=domainName, &
                                    xij=xij, &
                                    ans=obj%points, &
                                    nrow=nrow, &
                                    ncol=ncol)

CASE (elem%hexahedron)

  ncol = nipsx(1) * nipsy(1) * nipsz(1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Hexahedron_(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                                   quadType1=quadratureType1, &
                                   quadType2=quadratureType2, &
                                   quadType3=quadratureType3, &
                                   refHexahedron=domainName, &
                                   xij=xij, &
                                   alpha1=alpha1, &
                                   beta1=beta1, &
                                   lambda1=lambda1, &
                                   alpha2=alpha2, &
                                   beta2=beta2, &
                                   lambda2=lambda2, &
                                   alpha3=alpha3, &
                                   beta3=beta3, &
                                   lambda3=lambda3, &
                                   ans=obj%points, &
                                   nrow=nrow, &
                                   ncol=ncol)

CASE (elem%prism)

  ! nipsx and type 1 belong to the triangle, nipsz and type 3 to z
  ncol = nipsx(1) * nipsz(1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Prism_(nipsxy=nipsx, nipsz=nipsz, &
                              quadType1=quadratureType1, &
                              quadType2=quadratureType3, &
                              refPrism=domainName, xij=xij, &
                              alpha=alpha3, beta=beta3, lambda=lambda3, &
                              ans=obj%points, nrow=nrow, ncol=ncol)

  ! The triangle has no rule with nipsx points
  IF (ncol .EQ. 0) THEN
    CALL quad_Deallocate(obj)
    RETURN
  END IF

CASE (elem%pyramid)

  ! z always uses a Gauss-Jacobi rule, so type 3 is not used
  ncol = nipsx(1) * nipsy(1) * nipsz(1)
  CALL Reallocate(obj%points, nrow, ncol)
  CALL QuadraturePoint_Pyramid_(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                                quadType1=quadratureType1, &
                                quadType2=quadratureType2, &
                                refPyramid=domainName, xij=xij, &
                                alpha1=alpha1, beta1=beta1, &
                                lambda1=lambda1, alpha2=alpha2, &
                                beta2=beta2, lambda2=lambda2, &
                                ans=obj%points, nrow=nrow, ncol=ncol)

CASE DEFAULT
  CALL quad_Deallocate(obj)

#ifdef DEBUG_VER
  CALL Errormsg(msg="No case found for given topo", &
                file=__FILE__, &
                routine="obj_Initiate12()", &
                line=__LINE__, &
                unitno=stderr)
  STOP
#endif

  RETURN

END SELECT

obj%txi = SIZE(obj%points, 1) - 1
END PROCEDURE obj_Initiate12

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods

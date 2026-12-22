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

SUBMODULE(LagrangePolynomialUtility) Methods
USE Display_Method, ONLY: ToString
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Monomial
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeCoeff_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: LagrangeDegree_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeDOF_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeEvalAll_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Hexahedron_
USE HexahedronInterpolationUtility, ONLY: LagrangeInDOF_Hexahedron
USE LineInterpolationUtility, ONLY: EquidistancePoint_Line_
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: LagrangeCoeff_Line_
USE LineInterpolationUtility, ONLY: LagrangeDegree_Line
USE LineInterpolationUtility, ONLY: LagrangeDOF_Line
USE LineInterpolationUtility, ONLY: LagrangeEvalAll_Line_
USE LineInterpolationUtility, ONLY: LagrangeGradientEvalAll_Line_
USE LineInterpolationUtility, ONLY: LagrangeInDOF_Line
USE PrismInterpolationUtility, ONLY: EquidistancePoint_Prism_
USE PrismInterpolationUtility, ONLY: InterpolationPoint_Prism_
USE PrismInterpolationUtility, ONLY: LagrangeCoeff_Prism_
USE PrismInterpolationUtility, ONLY: LagrangeDegree_Prism
USE PrismInterpolationUtility, ONLY: LagrangeDOF_Prism
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism_
USE PrismInterpolationUtility, ONLY: LagrangeGradientEvalAll_Prism_
USE PrismInterpolationUtility, ONLY: LagrangeInDOF_Prism
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid_
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid_
USE PyramidInterpolationUtility, ONLY: LagrangeCoeff_Pyramid_
USE PyramidInterpolationUtility, ONLY: LagrangeDegree_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeDOF_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid_
USE PyramidInterpolationUtility, ONLY: LagrangeGradientEvalAll_Pyramid_
USE PyramidInterpolationUtility, ONLY: LagrangeInDOF_Pyramid
USE QuadrangleInterpolationUtility, ONLY: EquidistancePoint_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: LagrangeCoeff_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: LagrangeDegree_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: LagrangeDOF_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: LagrangeEvalAll_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Quadrangle_
USE QuadrangleInterpolationUtility, ONLY: LagrangeInDOF_Quadrangle
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: XiDimension
USE TetrahedronInterpolationUtility, ONLY: EquidistancePoint_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: &
  InterpolationPoint_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: LagrangeCoeff_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: LagrangeDegree_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: LagrangeDOF_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: LagrangeEvalAll_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: &
  LagrangeGradientEvalAll_Tetrahedron_
USE TetrahedronInterpolationUtility, ONLY: LagrangeInDOF_Tetrahedron
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle_
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeCoeff_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeDegree_Triangle
USE TriangleInterpolationUtility, ONLY: LagrangeDOF_Triangle
USE TriangleInterpolationUtility, ONLY: LagrangeEvalAll_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeGradientEvalAll_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeInDOF_Triangle

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                               LagrangeDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDOF1
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

ans = 0

SELECT CASE (topo)
CASE (Point)
  ans = 1
CASE (Line)
  ans = LagrangeDOF_Line(order=order)
CASE (Triangle)
  ans = LagrangeDOF_Triangle(order=order)
CASE (Quadrangle)
  ans = LagrangeDOF_Quadrangle(order=order)
CASE (Tetrahedron)
  ans = LagrangeDOF_Tetrahedron(order=order)
CASE (Hexahedron)
  ans = LagrangeDOF_Hexahedron(order=order)
CASE (Prism)
  ans = LagrangeDOF_Prism(order=order)
CASE (Pyramid)
  ans = LagrangeDOF_Pyramid(order=order)
END SELECT
END PROCEDURE LagrangeDOF1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDOF2
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ans = 1
CASE (Line)
  ans = LagrangeDOF_Line(order=p)
CASE (Triangle)
  ans = LagrangeDOF_Triangle(order=p)
CASE (Quadrangle)
  ans = LagrangeDOF_Quadrangle(p=p, q=q)
CASE (Tetrahedron)
  ans = LagrangeDOF_Tetrahedron(order=p)
CASE (Hexahedron)
  ans = LagrangeDOF_Hexahedron(p=p, q=q, r=r)
CASE (Prism)
  ans = LagrangeDOF_Prism(order=p)
CASE (Pyramid)
  ans = LagrangeDOF_Pyramid(order=p)
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE LagrangeDOF2

!----------------------------------------------------------------------------
!                                                             LagrangeInDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeInDOF
INTEGER(I4B) :: topo

! The element formulas hold only for order >= 1
IF (order .LT. 1_I4B) THEN
  ans = 0
  RETURN
END IF

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ans = 0
CASE (Line)
  ans = LagrangeInDOF_Line(order=order)
CASE (Triangle)
  ans = LagrangeInDOF_Triangle(order=order)
CASE (Quadrangle)
  ans = LagrangeInDOF_Quadrangle(order=order)
CASE (Tetrahedron)
  ans = LagrangeInDOF_Tetrahedron(order=order)
CASE (Hexahedron)
  ans = LagrangeInDOF_Hexahedron(order=order)
CASE (Prism)
  ans = LagrangeInDOF_Prism(order=order)
CASE (Pyramid)
  ans = LagrangeInDOF_Pyramid(order=order)
CASE DEFAULT
  ans = 0
END SELECT

END PROCEDURE LagrangeInDOF

!----------------------------------------------------------------------------
!                                                             LagrangeDegree
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDegree
INTEGER(I4B) :: topo
topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ! One basis function, the constant: one monomial with exponent 0.
  ALLOCATE (ans(1, 1))
  ans = 0
CASE (Line)
  ans = LagrangeDegree_Line(order=order)
CASE (Triangle)
  ans = LagrangeDegree_Triangle(order=order)
CASE (Quadrangle)
  ans = LagrangeDegree_Quadrangle(order=order)
CASE (Tetrahedron)
  ans = LagrangeDegree_Tetrahedron(order=order)
CASE (Hexahedron)
  ans = LagrangeDegree_Hexahedron(order=order)
CASE (Prism)
  ans = LagrangeDegree_Prism(order=order)
CASE (Pyramid)
  ! A pyramid has no monomial degrees, the table is empty.
  ans = LagrangeDegree_Pyramid(order=order)
CASE DEFAULT
  ALLOCATE (ans(0, 0))
END SELECT
END PROCEDURE LagrangeDegree

!----------------------------------------------------------------------------
!                                                       LagrangeVandermonde
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeVandermonde
INTEGER(I4B) :: nrow, ncol
nrow = SIZE(xij, 2)
ncol = LagrangeDOF(order=order, elemType=elemType)
CALL Reallocate(ans, nrow, ncol)
CALL LagrangeVandermonde_(xij=xij, order=order, elemType=elemType, ans=ans, &
                          nrow=nrow, ncol=ncol)
END PROCEDURE LagrangeVandermonde

!----------------------------------------------------------------------------
!                                                       LagrangeVandermonde_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeVandermonde1_
INTEGER(I4B), ALLOCATABLE :: degree(:, :)

! A point has one monomial, the constant 1. Fill it here, because the
! coordinates of a point may have no rows.
IF (ElementTopology(elemType) .EQ. Point) THEN
  nrow = SIZE(xij, 2)
  ncol = 1
  ans(1:nrow, 1) = 1.0_DFP
  RETURN
END IF

degree = LagrangeDegree(order=order, elemType=elemType)
CALL LagrangeVandermonde2_(xij=xij, degree=degree, ans=ans, nrow=nrow, &
                           ncol=ncol)
IF (ALLOCATED(degree)) DEALLOCATE (degree)
END PROCEDURE LagrangeVandermonde1_

!----------------------------------------------------------------------------
!                                                       LagrangeVandermonde_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeVandermonde2_
INTEGER(I4B) :: jj, nsd, ii

nrow = SIZE(xij, 2)
nsd = SIZE(degree, 2)
ncol = SIZE(degree, 1)

SELECT CASE (nsd)
CASE (1)

  DO CONCURRENT(ii=1:nrow, jj=1:ncol)
    ans(ii, jj) = xij(1, ii)**degree(jj, 1)
  END DO

CASE (2)

  DO CONCURRENT(ii=1:nrow, jj=1:ncol)
    ans(ii, jj) = xij(1, ii)**degree(jj, 1) * xij(2, ii)**degree(jj, 2)
  END DO

CASE (3)

  DO CONCURRENT(jj=1:ncol, ii=1:nrow)
    ans(ii, jj) = (xij(1, ii)**degree(jj, 1)) * (xij(2, ii)**degree(jj, 2))  &
                 & * (xij(3, ii)**degree(jj, 3))
  END DO

CASE DEFAULT
  ! Unsupported number of coordinates: no monomial is filled
  ncol = 0

END SELECT

END PROCEDURE LagrangeVandermonde2_

!----------------------------------------------------------------------------
!                                                          EquidistancePoint
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint
INTEGER(I4B) :: nrow, ncol

IF (PRESENT(xij)) THEN
  nrow = SIZE(xij, 1)
ELSE
  nrow = XiDimension(elemType)
END IF

ncol = LagrangeDOF(order=order, elemType=elemType)

ALLOCATE (ans(nrow, ncol))

CALL EquidistancePoint_(order=order, elemType=elemType, ans=ans, nrow=nrow, &
                        ncol=ncol, xij=xij)

! Unsupported topologies fill less; return only the filled part.
IF (nrow .NE. SIZE(ans, 1) .OR. ncol .NE. SIZE(ans, 2)) THEN
  ans = ans(1:nrow, 1:ncol)
END IF

END PROCEDURE EquidistancePoint

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

IF (PRESENT(xij)) THEN
  nrow = SIZE(xij, 1)
ELSE
  nrow = XiDimension(topo)
END IF

ncol = LagrangeDOF(order=order, elemType=elemType)

SELECT CASE (topo)

CASE (Point)

  IF (PRESENT(xij)) THEN
    ncol = 1
    ans(1:nrow, 1) = xij(1:nrow, 1)
  ELSE
    nrow = 0
    ncol = 0
  END IF

CASE (Line)
  CALL EquidistancePoint_Line_(order=order, xij=xij, ans=ans, nrow=nrow, &
                               ncol=ncol)

CASE (Triangle)
  CALL EquidistancePoint_Triangle_(order=order, xij=xij, nrow=nrow, &
                                   ncol=ncol, ans=ans)

CASE (Quadrangle)
  CALL EquidistancePoint_Quadrangle_(order=order, xij=xij, ans=ans, &
                                     nrow=nrow, ncol=ncol)

CASE (Tetrahedron)
  CALL EquidistancePoint_Tetrahedron_(order=order, xij=xij, ans=ans, &
                                      nrow=nrow, ncol=ncol)

CASE (Hexahedron)
  CALL EquidistancePoint_Hexahedron_(order=order, xij=xij, ans=ans, &
                                     nrow=nrow, ncol=ncol)

CASE (Prism)
  CALL EquidistancePoint_Prism_(order=order, xij=xij, ans=ans, &
                                nrow=nrow, ncol=ncol)

CASE (Pyramid)
  CALL EquidistancePoint_Pyramid_(order=order, xij=xij, ans=ans, &
                                  nrow=nrow, ncol=ncol)

CASE DEFAULT
  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                routine="EquidistancePoint_()", &
                unitno=stderr, line=__LINE__, file=__FILE__)
  RETURN
END SELECT

END PROCEDURE EquidistancePoint_

!----------------------------------------------------------------------------
!                                                         InterpolationPoint
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint
INTEGER(I4B) :: nrow, ncol

IF (PRESENT(xij)) THEN
  nrow = SIZE(Xij, 1)
ELSE
  nrow = XiDimension(elemType)
END IF

ncol = LagrangeDOF(order=order, elemType=elemType)
ALLOCATE (ans(nrow, ncol))

CALL InterpolationPoint_(order=order, elemType=elemType, ipType=ipType, &
     xij=xij, layout=layout, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
                         nrow=nrow, ncol=ncol)

! Unsupported topologies fill less; return only the filled part.
IF (nrow .NE. SIZE(ans, 1) .OR. ncol .NE. SIZE(ans, 2)) THEN
  ans = ans(1:nrow, 1:ncol)
END IF

END PROCEDURE InterpolationPoint

!----------------------------------------------------------------------------
!                                                         InterpolationPoint
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)

CASE (Point)

  ! A point has one interpolation point: the first column of xij.
  IF (PRESENT(xij)) THEN
    nrow = SIZE(xij, 1)
    ncol = 1
    ans(1:nrow, 1) = xij(1:nrow, 1)
    RETURN
  END IF

  nrow = 0
  ncol = 0

CASE (Line)
  CALL InterpolationPoint_Line_(order=order, ipType=ipType, ans=ans, &
       nrow=nrow, ncol=ncol, xij=xij, layout=layout, alpha=alpha, beta=beta, &
                                lambda=lambda)

CASE (Triangle)
  CALL InterpolationPoint_Triangle_(order=order, ipType=ipType, ans=ans, &
       nrow=nrow, ncol=ncol, xij=xij, layout=layout, alpha=alpha, beta=beta, &
                                    lambda=lambda)

CASE (Quadrangle)
  CALL InterpolationPoint_Quadrangle_(order=order, ipType=ipType, ans=ans, &
                  nrow=nrow, ncol=ncol, xij=xij, layout=layout, alpha=alpha, &
                                      beta=beta, lambda=lambda)

CASE (Tetrahedron)
  CALL InterpolationPoint_Tetrahedron_(order=order, ipType=ipType, ans=ans, &
                  nrow=nrow, ncol=ncol, xij=xij, layout=layout, alpha=alpha, &
                                       beta=beta, lambda=lambda)

CASE (Hexahedron)
  ! InterpolationPoint_Hexahedron_ is not implemented, so call the
  ! allocating function and copy its result into ans.
  BLOCK
    REAL(DFP), ALLOCATABLE :: temp(:, :)
    temp = InterpolationPoint_Hexahedron(order=order, ipType=ipType, &
                                         layout=layout, xij=xij, &
                                         alpha=alpha, beta=beta, &
                                         lambda=lambda)
    nrow = SIZE(temp, 1)
    ncol = SIZE(temp, 2)
    ans(1:nrow, 1:ncol) = temp(1:nrow, 1:ncol)
  END BLOCK

CASE (Prism)
  CALL InterpolationPoint_Prism_(order=order, ipType=ipType, ans=ans, &
                                 nrow=nrow, ncol=ncol, layout=layout, &
                                 xij=xij, alpha=alpha, beta=beta, &
                                 lambda=lambda)

CASE (Pyramid)
  CALL InterpolationPoint_Pyramid_(order=order, ipType=ipType, ans=ans, &
                                   nrow=nrow, ncol=ncol, layout=layout, &
                                   xij=xij, alpha=alpha, beta=beta, &
                                   lambda=lambda)

CASE DEFAULT
  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                routine="InterpolationPoint_()", &
                unitno=stderr, line=__LINE__, file=__FILE__)
  RETURN
END SELECT

END PROCEDURE InterpolationPoint_

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff1_
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)

CASE (Point)
  ! A point has one basis function, the constant 1.
  tsize = 1
  ans(1) = 1.0_DFP

CASE (Line)
  CALL LagrangeCoeff_Line_(order=order, xij=xij, i=i, &
                           ans=ans, tsize=tsize)

CASE (Triangle)
  CALL LagrangeCoeff_Triangle_(order=order, xij=xij, i=i, &
                               ans=ans, tsize=tsize)

CASE (Quadrangle)
  CALL LagrangeCoeff_Quadrangle_(order=order, xij=xij, i=i, &
                                 ans=ans, tsize=tsize)

CASE (Tetrahedron)
  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, i=i, &
                                  ans=ans, tsize=tsize)

CASE (Hexahedron)
  CALL LagrangeCoeff_Hexahedron_(order=order, xij=xij, i=i, &
                                 ans=ans, tsize=tsize)

CASE (Prism)
  CALL LagrangeCoeff_Prism_(order=order, xij=xij, i=i, ans=ans, &
                            tsize=tsize)

CASE (Pyramid)
  ! The coefficients refer to the orthogonal basis of the biunit pyramid.
  CALL LagrangeCoeff_Pyramid_(order=order, xij=xij, i=i, ans=ans, &
                              tsize=tsize)

CASE DEFAULT
  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                routine="LagrangeCoeff1_()", &
                unitno=stderr, line=__LINE__, file=__FILE__)
  RETURN
END SELECT

END PROCEDURE LagrangeCoeff1_

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff2_
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ! A point has one basis function, the constant 1.
  nrow = 1
  ncol = 1
  ans(1, 1) = 1.0_DFP

CASE (Line)
  CALL LagrangeCoeff_Line_(order=order, xij=xij, ans=ans, &
                           nrow=nrow, ncol=ncol)

CASE (Triangle)
  CALL LagrangeCoeff_Triangle_(order=order, xij=xij, basisType=Monomial, &
                            refTriangle="UNIT", ans=ans, nrow=nrow, ncol=ncol)

CASE (Quadrangle)
  CALL LagrangeCoeff_Quadrangle_(order=order, xij=xij, &
                                 ans=ans, nrow=nrow, ncol=ncol)

CASE (Tetrahedron)
  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, &
                                  ans=ans, nrow=nrow, ncol=ncol)

CASE (Hexahedron)
  CALL LagrangeCoeff_Hexahedron_(order=order, xij=xij, &
                                 ans=ans, nrow=nrow, ncol=ncol)

CASE (Prism)
  CALL LagrangeCoeff_Prism_(order=order, xij=xij, ans=ans, nrow=nrow, &
                            ncol=ncol)

CASE (Pyramid)
  ! The coefficients refer to the orthogonal basis of the biunit pyramid.
  CALL LagrangeCoeff_Pyramid_(order=order, xij=xij, ans=ans, nrow=nrow, &
                              ncol=ncol)

CASE DEFAULT
  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                unitno=stderr, line=__LINE__, routine="LagrangeCoeff2_()", &
                file=__FILE__)
END SELECT
END PROCEDURE LagrangeCoeff2_

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff3_
INTEGER(I4B) :: topo
topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ! A point has one basis function, the constant 1.
  tsize = 1
  ans(1) = 1.0_DFP

CASE (Line)
  CALL LagrangeCoeff_Line_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                           ans=ans, tsize=tsize)

CASE (Triangle)
  CALL LagrangeCoeff_Triangle_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                               ans=ans, tsize=tsize)

CASE (Quadrangle)
 CALL LagrangeCoeff_Quadrangle_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                                 ans=ans, tsize=tsize)

CASE (Tetrahedron)
CALL LagrangeCoeff_Tetrahedron_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                                  ans=ans, tsize=tsize)

CASE (Hexahedron)
 CALL LagrangeCoeff_Hexahedron_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                                 ans=ans, tsize=tsize)

CASE (Prism)
  CALL LagrangeCoeff_Prism_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                            ans=ans, tsize=tsize)

CASE (Pyramid)
  CALL LagrangeCoeff_Pyramid_(order=order, i=i, v=v, isVandermonde=.TRUE., &
                              ans=ans, tsize=tsize)

CASE DEFAULT
  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                routine="LagrangeCoeff3_()", unitno=stderr, line=__LINE__, &
                file=__FILE__)
  RETURN
END SELECT

END PROCEDURE LagrangeCoeff3_

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff4_
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ! A point has one basis function, the constant 1.
  tsize = 1
  ans(1) = 1.0_DFP

CASE (Line)
  CALL LagrangeCoeff_Line_(order=order, i=i, v=v, ipiv=ipiv, &
                           ans=ans, tsize=tsize)

CASE (Triangle)
  CALL LagrangeCoeff_Triangle_(order=order, i=i, v=v, ipiv=ipiv, &
                               ans=ans, tsize=tsize)

CASE (Quadrangle)
  CALL LagrangeCoeff_Quadrangle_(order=order, i=i, v=v, ipiv=ipiv, &
                                 ans=ans, tsize=tsize)

CASE (Tetrahedron)
  CALL LagrangeCoeff_Tetrahedron_(order=order, i=i, v=v, ipiv=ipiv, &
                                  ans=ans, tsize=tsize)

CASE (Hexahedron)
  CALL LagrangeCoeff_Hexahedron_(order=order, i=i, v=v, ipiv=ipiv, &
                                 ans=ans, tsize=tsize)

CASE (Prism)
  CALL LagrangeCoeff_Prism_(order=order, i=i, v=v, ipiv=ipiv, &
                            ans=ans, tsize=tsize)

CASE (Pyramid)
  CALL LagrangeCoeff_Pyramid_(order=order, i=i, v=v, ipiv=ipiv, &
                              ans=ans, tsize=tsize)

CASE DEFAULT
  CALL Errormsg( &
    msg="No CASE FOUND: elemType="//ToString(elemType), &
    routine="LagrangeCoeff4_()", &
    unitno=stderr, line=__LINE__, file=__FILE__)
  RETURN
END SELECT

END PROCEDURE LagrangeCoeff4_

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff1
INTEGER(I4B) :: tsize
CALL LagrangeCoeff1_(order=order, elemType=elemType, i=i, xij=xij, ans=ans, &
                     tsize=tsize)
! Pyramid fills nothing; return zeros, not garbage.
IF (tsize .EQ. 0) ans = 0.0_DFP

END PROCEDURE LagrangeCoeff1

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff2
INTEGER(I4B) :: nrow, ncol
CALL LagrangeCoeff2_(order=order, elemType=elemType, xij=xij, ans=ans, &
                     nrow=nrow, ncol=ncol)
! Pyramid fills nothing; return zeros, not garbage.
IF (nrow .EQ. 0 .OR. ncol .EQ. 0) ans = 0.0_DFP

END PROCEDURE LagrangeCoeff2

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff3
INTEGER(I4B) :: tsize
CALL LagrangeCoeff3_(order=order, elemType=elemType, i=i, v=v, &
                     isVandermonde=isVandermonde, ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff3

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff4
INTEGER(I4B) :: tsize
CALL LagrangeCoeff4_(order=order, elemType=elemType, i=i, v=v, ipiv=ipiv, &
                     ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff4

!----------------------------------------------------------------------------
!                                                           LagrangeEvalAll
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll1
INTEGER(I4B) :: nrow, ncol
CALL LagrangeEvalAll1_(order=order, elemType=elemType, x=x, xij=xij, &
          ans=ans, nrow=nrow, ncol=ncol, domainName=domainName, coeff=coeff, &
           firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
                       lambda=lambda)
! Pyramid fills nothing; return zeros, not garbage.
IF (nrow .EQ. 0 .OR. ncol .EQ. 0) ans = 0.0_DFP
END PROCEDURE LagrangeEvalAll1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll1_
INTEGER(I4B) :: topo

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ! A point has one basis function, the constant 1.
  nrow = SIZE(x, 2)
  ncol = 1
  ans(1:nrow, 1) = 1.0_DFP
  CALL PointCoeff(coeff=coeff, firstCall=firstCall)

CASE (Line)
  CALL LagrangeEvalAll_Line_(order=order, xij=xij, x=x, coeff=coeff, &
           firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
                             lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE (Triangle)
  CALL LagrangeEvalAll_Triangle_(order=order, x=x, xij=xij, &
                   refTriangle=domainName, coeff=coeff, firstCall=firstCall, &
        basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
                                 nrow=nrow, ncol=ncol)

CASE (Quadrangle)
  CALL LagrangeEvalAll_Quadrangle_(order=order, x=x, xij=xij, &
         coeff=coeff, firstCall=firstCall, basisType=basisType, alpha=alpha, &
                      beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE (Tetrahedron)
  CALL LagrangeEvalAll_Tetrahedron_(order=order, x=x, xij=xij, &
                refTetrahedron=domainName, coeff=coeff, firstCall=firstCall, &
        basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
                                    nrow=nrow, ncol=ncol)

CASE (Hexahedron)
  CALL LagrangeEvalAll_Hexahedron_(order=order, x=x, xij=xij, &
         coeff=coeff, firstCall=firstCall, basisType=basisType, alpha=alpha, &
                      beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE (Prism)
  ! The Prism routine declares coeff with explicit shape, so pass the
  ! leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeEvalAll_Prism_( &
      order=order, x=x, xij=xij, refPrism=domainName, &
      coeff=coeff(1:SIZE(xij, 2), 1:SIZE(xij, 2)), firstCall=firstCall, &
      basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
      nrow=nrow, ncol=ncol)
  ELSE
    CALL LagrangeEvalAll_Prism_( &
      order=order, x=x, xij=xij, refPrism=domainName, firstCall=firstCall, &
      basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
      nrow=nrow, ncol=ncol)
  END IF

CASE (Pyramid)
  ! The Pyramid routine declares coeff with explicit shape, so pass the
  ! leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeEvalAll_Pyramid_( &
      order=order, x=x, xij=xij, refPyramid=domainName, &
      coeff=coeff(1:SIZE(xij, 2), 1:SIZE(xij, 2)), firstCall=firstCall, &
      basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
      nrow=nrow, ncol=ncol)
  ELSE
    CALL LagrangeEvalAll_Pyramid_( &
      order=order, x=x, xij=xij, refPyramid=domainName, &
      firstCall=firstCall, &
      basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
      nrow=nrow, ncol=ncol)
  END IF

CASE DEFAULT
  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                routine="LagrangeEvalAll1_()", &
                unitno=stderr, line=__LINE__, file=__FILE__)
  RETURN
END SELECT

END PROCEDURE LagrangeEvalAll1_

!----------------------------------------------------------------------------
!                                                 LagrangeGradientEvalAll
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll1
INTEGER(I4B) :: dim1, dim2, dim3
CALL LagrangeGradientEvalAll1_(order=order, elemType=elemType, x=x, xij=xij, &
            ans=ans, dim1=dim1, dim2=dim2, dim3=dim3, domainName=domainName, &
         coeff=coeff, firstCall=firstCall, basisType=basisType, alpha=alpha, &
                               beta=beta, lambda=lambda)
! Pyramid fills nothing; return zeros, not garbage.
IF (dim1 .EQ. 0 .OR. dim2 .EQ. 0 .OR. dim3 .EQ. 0) ans = 0.0_DFP
END PROCEDURE LagrangeGradientEvalAll1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll1_
INTEGER(I4B) :: topo, n

n = SIZE(xij, 2)
dim1 = SIZE(x, 2)
dim2 = n
dim3 = SIZE(x, 1)

topo = ElementTopology(elemType)

SELECT CASE (topo)
CASE (Point)
  ! A point has one basis function, the constant 1. Its gradient is 0.
  dim2 = 1
  ans(1:dim1, 1, 1:dim3) = 0.0_DFP
  CALL PointCoeff(coeff=coeff, firstCall=firstCall)

CASE (Line)

#ifdef DEBUG_VER

  IF (SIZE(x, 1) .NE. 1 .OR. SIZE(xij, 1) .NE. 1) THEN
    CALL Errormsg(msg="SIZE(x, 1) or SIZE(xij, 1) .NE. 1", &
                  routine="LagrangeGradientEvalAll1_()", unitno=stderr, &
                  line=__LINE__, file=__FILE__)
    RETURN
  END IF

#endif

  ! The Line routine declares coeff with explicit shape, so pass the
  ! leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeGradientEvalAll_Line_( &
      order=order, x=x, xij=xij, coeff=coeff(1:n, 1:n), &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  ELSE
    CALL LagrangeGradientEvalAll_Line_( &
      order=order, x=x, xij=xij, &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  END IF

CASE (Triangle)

#ifdef DEBUG_VER

  IF (SIZE(x, 1) .NE. 2 .OR. SIZE(xij, 1) .NE. 2) THEN
    CALL Errormsg(msg="SIZE(x, 1) or SIZE(xij, 1) .NE. 2", &
                  routine="LagrangeGradientEvalAll1_()", &
                  unitno=stderr, line=__LINE__, file=__FILE__)
    RETURN
  END IF

#endif

  CALL LagrangeGradientEvalAll_Triangle_(order=order, ans=ans, dim1=dim1, &
    dim2=dim2, dim3=dim3, x=x, xij=xij, refTriangle=domainName, coeff=coeff, &
           firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
                                         lambda=lambda)

CASE (Quadrangle)

#ifdef DEBUG_VER
  IF (SIZE(x, 1) .NE. 2 .OR. SIZE(xij, 1) .NE. 2) THEN
    CALL Errormsg( &
      msg="SIZE(x, 1) or SIZE(xij, 1) .NE. 2", &
      routine="LagrangeGradientEvalAll1_()", &
      unitno=stderr, line=__LINE__, file=__FILE__)
    RETURN
  END IF

#endif

  CALL LagrangeGradientEvalAll_Quadrangle_(order=order, x=x, xij=xij, &
         coeff=coeff, firstCall=firstCall, basisType=basisType, alpha=alpha, &
           beta=beta, lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)

CASE (Tetrahedron)

#ifdef DEBUG_VER

  IF (SIZE(x, 1) .NE. 3 .OR. SIZE(xij, 1) .NE. 3) THEN
    CALL Errormsg(msg="SIZE(x, 1) or SIZE(xij, 1) .NE. 3", &
                  routine="LagrangeGradientEvalAll1_()", &
                  unitno=stderr, line=__LINE__, file=__FILE__)
    RETURN
  END IF

#endif

  ! The Tetrahedron routine declares coeff with explicit shape, so pass
  ! the leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeGradientEvalAll_Tetrahedron_( &
      order=order, x=x, xij=xij, refTetrahedron=domainName, &
      coeff=coeff(1:n, 1:n), &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  ELSE
    CALL LagrangeGradientEvalAll_Tetrahedron_( &
      order=order, x=x, xij=xij, refTetrahedron=domainName, &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  END IF

CASE (Hexahedron)

#ifdef DEBUG_VER

  IF (SIZE(x, 1) .NE. 3 .OR. SIZE(xij, 1) .NE. 3) THEN
    CALL Errormsg(msg="SIZE(x, 1) or SIZE(xij, 1) .NE. 3", &
                  routine="LagrangeGradientEvalAll1_()", &
                  unitno=stderr, line=__LINE__, file=__FILE__)
    RETURN
  END IF

#endif

  ! The Hexahedron routine declares coeff with explicit shape, so pass
  ! the leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeGradientEvalAll_Hexahedron_( &
      order=order, x=x, xij=xij, coeff=coeff(1:n, 1:n), &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  ELSE
    CALL LagrangeGradientEvalAll_Hexahedron_( &
      order=order, x=x, xij=xij, &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  END IF

CASE (Prism)

#ifdef DEBUG_VER

  IF (SIZE(x, 1) .NE. 3 .OR. SIZE(xij, 1) .NE. 3) THEN
    CALL Errormsg(msg="SIZE(x, 1) or SIZE(xij, 1) .NE. 3", &
                  routine="LagrangeGradientEvalAll1_()", &
                  unitno=stderr, line=__LINE__, file=__FILE__)
    RETURN
  END IF

#endif

  ! The Prism routine declares coeff with explicit shape, so pass the
  ! leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeGradientEvalAll_Prism_( &
      order=order, x=x, xij=xij, refPrism=domainName, &
      coeff=coeff(1:n, 1:n), &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  ELSE
    CALL LagrangeGradientEvalAll_Prism_( &
      order=order, x=x, xij=xij, refPrism=domainName, &
      firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
      lambda=lambda, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  END IF

CASE (Pyramid)
  ! The Pyramid routine declares coeff with explicit shape, so pass the
  ! leading n by n block, not the whole array.
  IF (PRESENT(coeff)) THEN
    CALL LagrangeGradientEvalAll_Pyramid_( &
      order=order, x=x, xij=xij, refPyramid=domainName, &
      coeff=coeff(1:n, 1:n), firstCall=firstCall, &
      basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
      dim1=dim1, dim2=dim2, dim3=dim3)
  ELSE
    CALL LagrangeGradientEvalAll_Pyramid_( &
      order=order, x=x, xij=xij, refPyramid=domainName, &
      firstCall=firstCall, &
      basisType=basisType, alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
      dim1=dim1, dim2=dim2, dim3=dim3)
  END IF

CASE DEFAULT

  CALL Errormsg(msg="No CASE FOUND: elemType="//ToString(elemType), &
                routine="LagrangeGradientEvalAll1_()", &
                unitno=stderr, line=__LINE__, file=__FILE__)
  RETURN

END SELECT
END PROCEDURE LagrangeGradientEvalAll1_

!----------------------------------------------------------------------------
!                                                                 PointCoeff
!----------------------------------------------------------------------------

!> Sets the coefficient of the one basis function of a point to 1.
! It writes `coeff(1, 1)` only when `coeff` is present and `firstCall`
! is true or absent.

SUBROUTINE PointCoeff(coeff, firstCall)
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
  !! coefficients of the Lagrange polynomials
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
  !! if true or absent, build `coeff`
  LOGICAL(LGT) :: isFirst

  IF (.NOT. PRESENT(coeff)) RETURN
  isFirst = .TRUE.
  IF (PRESENT(firstCall)) isFirst = firstCall
  IF (isFirst) coeff(1, 1) = 1.0_DFP
END SUBROUTINE PointCoeff

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

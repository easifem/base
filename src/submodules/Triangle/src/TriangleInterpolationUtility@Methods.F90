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

SUBMODULE(TriangleInterpolationUtility) Methods
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE IntegerUtility, ONLY: NumberOfTuples => SIZE
USE LineInterpolationUtility, ONLY: EquidistanceInPoint_Line_
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE MappingUtility, ONLY: FromUnitTriangle2Triangle_
USE RecursiveNodesUtility, ONLY: RecursiveNode2D_
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

CHARACTER(*), PARAMETER :: modName = &
                           "TriangleInterpolationUtility@Methods.F90"

CONTAINS

!----------------------------------------------------------------------------
!                                                      GetTotalDOF_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalDOF_Triangle
ans = (order + 1) * (order + 2) / 2_I4B
END PROCEDURE GetTotalDOF_Triangle

!----------------------------------------------------------------------------
!                                                    LagrangeInDOF_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalInDOF_Triangle
ans = (order - 1) * (order - 2) / 2_I4B
END PROCEDURE GetTotalInDOF_Triangle

!----------------------------------------------------------------------------
!                                                   RefElemDomain_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE RefElemDomain_Triangle
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "RefElemDomain_Triangle()"
#endif

CHARACTER(2) :: bc
CHARACTER(1) :: bi

! Assignment pads or truncates, so short names are not read past their end
bc = UpperCase(baseContinuity)
bi = UpperCase(baseInterpol)

ans = ""

SELECT CASE (bc)

! H1, HDiv, HCurl, DG: the domain depends only on the basis family
CASE ("H1", "HD", "HC", "DG")

  SELECT CASE (bi)

  !! Lagrange ! Serendipity
  CASE ("L", "S")
    ans = "UNIT"

  !! Hierarchical
  CASE ("H")
    ans = "BIUNIT"

  !! Orthognal
  CASE ("O")
    ans = "BIUNIT"

  CASE DEFAULT

#ifdef DEBUG_VER
    CALL AssertError1(math%no, myName, modName, &
                      __LINE__, &
                      "No case found for given baseInterpol="// &
                      TRIM(baseInterpol))
#endif

  END SELECT

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, modName, &
                    __LINE__, &
                    "No case found for given baseContinuity="// &
                    TRIM(baseContinuity))
#endif
END SELECT

END PROCEDURE RefElemDomain_Triangle

!----------------------------------------------------------------------------
!                                                       FacetConnectivity
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetConnectivity_Triangle
ans(1:2, 1) = [1, 2]
ans(1:2, 2) = [2, 3]
ans(1:2, 3) = [3, 1]
END PROCEDURE FacetConnectivity_Triangle

!----------------------------------------------------------------------------
!                                                 EquidistancePoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Triangle
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: isok

nrow = 2
isok = PRESENT(xij)
IF (isok) nrow = SIZE(xij, 1)

ncol = LagrangeDOF_Triangle(order=order)
ALLOCATE (ans(nrow, ncol))

CALL EquidistancePoint_Triangle_(order=order, xij=xij, ans=ans, nrow=nrow, &
                                 ncol=ncol)
END PROCEDURE EquidistancePoint_Triangle

!----------------------------------------------------------------------------
!                                                 EquidistancePoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Triangle_
INTEGER(I4B) :: i1, i2, aint, bint
REAL(DFP) :: x(3, 3), xin(3, 3), e1(3), e2(3), lam, avar, mu
LOGICAL(LGT) :: isok

x = 0.0_DFP
xin = 0.0_DFP
e1 = 0.0_DFP
e2 = 0.0_DFP

isok = PRESENT(xij)

IF (isok) THEN
  nrow = SIZE(xij, 1)
  x(1:nrow, 1:3) = xij(1:nrow, 1:3)
ELSE
  nrow = 2_I4B
  x(1:nrow, 1) = [math%zero, math%zero]
  x(1:nrow, 2) = [math%one, math%zero]
  x(1:nrow, 3) = [math%zero, math%one]
END IF

ncol = LagrangeDOF_Triangle(order=order)

!! order 0 has one point, the centroid
isok = order .EQ. 0_I4B
IF (isok) THEN
  ans(1:nrow, 1) = (x(1:nrow, 1) + x(1:nrow, 2) + x(1:nrow, 3)) / 3.0_DFP
  RETURN
END IF

!! points on vertex
ans(1:nrow, 1:3) = x(1:nrow, 1:3)

!! points on edge
i2 = 3
isok = order .GT. 1_I4B
IF (isok) THEN
  i1 = i2 + 1
  ! i1 = i2 + 1; i2 = i1 + ne - 1
  CALL EquidistanceInPoint_Line_(order=order, xij=x(1:nrow, [1, 2]), &
                                 ans=ans(:, i1:), nrow=aint, ncol=bint)

  i1 = i1 + bint
  CALL EquidistanceInPoint_Line_(order=order, xij=x(1:nrow, [2, 3]), &
                                 ans=ans(:, i1:), nrow=aint, ncol=bint)

  i1 = i1 + bint
  CALL EquidistanceInPoint_Line_(order=order, xij=x(1:nrow, [3, 1]), &
                                 ans=ans(:, i1:), nrow=aint, ncol=bint)
  i2 = i1 + bint - 1
END IF

isok = order .LE. 2_I4B
IF (isok) RETURN

!! points on face
isok = order .EQ. 3_I4B
IF (isok) THEN
  i1 = i2 + 1
  ans(1:nrow, i1) = (x(1:nrow, 1) + x(1:nrow, 2) + x(1:nrow, 3)) / 3.0_DFP
  RETURN
END IF

e1 = x(:, 2) - x(:, 1)
avar = NORM2(e1)
e1 = e1 / avar
lam = avar / order
e2 = x(:, 3) - x(:, 1)
avar = NORM2(e2)
e2 = e2 / avar
mu = avar / order
xin(1:nrow, 1) = x(1:nrow, 1) + lam * e1(1:nrow) + mu * e2(1:nrow)

e1 = x(:, 3) - x(:, 2)
avar = NORM2(e1)
e1 = e1 / avar
lam = avar / order
e2 = x(:, 1) - x(:, 2)
avar = NORM2(e2)
e2 = e2 / avar
mu = avar / order
xin(1:nrow, 2) = x(1:nrow, 2) + lam * e1(1:nrow) + mu * e2(1:nrow)

e1 = x(:, 1) - x(:, 3)
avar = NORM2(e1)
e1 = e1 / avar
lam = avar / order
e2 = x(:, 2) - x(:, 3)
avar = NORM2(e2)
e2 = e2 / avar
mu = avar / order
xin(1:nrow, 3) = x(1:nrow, 3) + lam * e1(1:nrow) + mu * e2(1:nrow)

i1 = i2 + 1
CALL EquidistancePoint_Triangle_(order=order - 3, &
                                 xij=xin(1:nrow, 1:3), &
                                 ans=ans(1:nrow, i1:), &
                                 nrow=aint, ncol=bint)
END PROCEDURE EquidistancePoint_Triangle_

!----------------------------------------------------------------------------
!                                              EquidistanceInPoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistanceInPoint_Triangle
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: isok

isok = order .LT. 3_I4B
IF (isok) THEN
  ALLOCATE (ans(0, 0))
  RETURN
END IF

isok = PRESENT(xij)
nrow = 2_I4B
IF (isok) nrow = SIZE(xij, 1)
ncol = LagrangeInDOF_Triangle(order=order)

ALLOCATE (ans(nrow, ncol))

CALL EquidistanceInPoint_Triangle_(order=order, ans=ans, nrow=nrow, &
                                   ncol=ncol, xij=xij)
END PROCEDURE EquidistanceInPoint_Triangle

!----------------------------------------------------------------------------
!                                               EquidistanceInPoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistanceInPoint_Triangle_
REAL(DFP) :: x(3, 3), xin(3, 3), e1(3), e2(3), lam, avar, mu
INTEGER(I4B) :: aint, bint
LOGICAL(LGT) :: isok

nrow = 0
ncol = 0

isok = order .LT. 3_I4B
IF (isok) RETURN

x = 0.0_DFP
xin = 0.0_DFP
e1 = 0.0_DFP
e2 = 0.0_DFP

isok = PRESENT(xij)
nrow = 2_I4B
x(1:nrow, 1) = [math%zero, math%zero]
x(1:nrow, 2) = [math%one, math%zero]
x(1:nrow, 3) = [math%zero, math%one]

IF (isok) THEN
  nrow = SIZE(xij, 1)
  x(1:nrow, 1:3) = xij(1:nrow, 1:3)
END IF

ncol = LagrangeInDOF_Triangle(order=order)

!! points on face
isok = order .EQ. 3_I4B
IF (isok) THEN
  ans(1:nrow, 1) = (x(1:nrow, 1) + x(1:nrow, 2) + x(1:nrow, 3)) / 3.0_DFP
  RETURN
END IF

e1 = x(:, 2) - x(:, 1)
avar = NORM2(e1)
e1 = e1 / avar
lam = avar / order
e2 = x(:, 3) - x(:, 1)
avar = NORM2(e2)
e2 = e2 / avar
mu = avar / order
xin(1:nrow, 1) = x(1:nrow, 1) + lam * e1(1:nrow) + mu * e2(1:nrow)

e1 = x(:, 3) - x(:, 2)
avar = NORM2(e1)
e1 = e1 / avar
lam = avar / order
e2 = x(:, 1) - x(:, 2)
avar = NORM2(e2)
e2 = e2 / avar
mu = avar / order
xin(1:nrow, 2) = x(1:nrow, 2) + lam * e1(1:nrow) + mu * e2(1:nrow)

e1 = x(:, 1) - x(:, 3)
avar = NORM2(e1)
e1 = e1 / avar
lam = avar / order
e2 = x(:, 2) - x(:, 3)
avar = NORM2(e2)
e2 = e2 / avar
mu = avar / order
xin(1:nrow, 3) = x(1:nrow, 3) + lam * e1(1:nrow) + mu * e2(1:nrow)

CALL EquidistancePoint_Triangle_(order=order - 3, xij=xin(1:nrow, 1:3), &
                                 ans=ans, nrow=aint, ncol=bint)

END PROCEDURE EquidistanceInPoint_Triangle_

!----------------------------------------------------------------------------
!                                                   BlythPozrikidis_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE BlythPozrikidis_Triangle
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: isok

isok = PRESENT(xij)
ncol = LagrangeDOF_Triangle(order=order)
nrow = 2
IF (isok) nrow = SIZE(xij, 1)
ALLOCATE (ans(nrow, ncol))
CALL BlythPozrikidis_Triangle_( &
  order=order, ipType=ipType, ans=ans, nrow=nrow, ncol=ncol, &
  layout=layout, xij=xij, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE BlythPozrikidis_Triangle

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BlythPozrikidis_Triangle_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "BlythPozrikidis_Triangle_()"
#endif

INTEGER(I4B), PARAMETER :: max_order = 30
REAL(DFP), PARAMETER :: x(2) = [0.0_DFP, 1.0_DFP]

REAL(DFP) :: v(max_order + 1), xi(max_order + 1, max_order + 1), &
             eta(max_order + 1, max_order + 1), temp(2, 512)

INTEGER(I4B) :: ii, jj, kk, tsize

LOGICAL(LGT) :: isx

CALL InterpolationPoint_Line_(order=order, ipType=ipType, xij=x, &
                              layout="INCREASING", lambda=lambda, &
                              beta=beta, alpha=alpha, ans=v, tsize=tsize)

ncol = LagrangeDOF_Triangle(order=order)
nrow = 2

isx = math%no
IF (PRESENT(xij)) isx = math%yes
IF (isx) nrow = SIZE(xij, 1)

xi(1:order + 1, 1:order + 1) = math%zero
eta(1:order + 1, 1:order + 1) = math%zero

DO ii = 1, order + 1
  DO jj = 1, order + 2 - ii
    kk = order + 3 - ii - jj
    xi(ii, jj) = (math%one + math%two * v(ii) - v(jj) - v(kk)) / math%three
    eta(ii, jj) = (math%one + math%two * v(jj) - v(ii) - v(kk)) / math%three
  END DO
END DO

SELECT CASE (layout)

CASE ("VEFC")

  CALL IJ2VEFC_Triangle(xi=xi, eta=eta, temp=temp, order=order, N=ncol)

  IF (isx) THEN
    CALL FromUnitTriangle2Triangle_( &
      xin=temp(1:2, 1:ncol), x1=xij(:, 1), x2=xij(:, 2), x3=xij(:, 3), &
      ans=ans, nrow=nrow, ncol=ncol)
    RETURN
  END IF

  ans(1:2, 1:ncol) = temp(1:2, 1:ncol)

CASE DEFAULT

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, modName, &
                    __LINE__, &
                    "layout=VEFC is allowed, found layout is "//TRIM(layout))
#endif

END SELECT
END PROCEDURE BlythPozrikidis_Triangle_

!----------------------------------------------------------------------------
!                                                            Isaac_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Isaac_Triangle
INTEGER(I4B) :: nrow, ncol

ncol = NumberOfTuples(n=order, d=2)
nrow = 2
IF (PRESENT(xij)) nrow = SIZE(xij, 1)

ALLOCATE (ans(nrow, ncol))

CALL Isaac_Triangle_(order=order, ipType=ipType, ans=ans, nrow=nrow, &
                     ncol=ncol, layout=layout, xij=xij, alpha=alpha, &
                     beta=beta, lambda=lambda)
END PROCEDURE Isaac_Triangle

!----------------------------------------------------------------------------
!                                                             Isaac_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Isaac_Triangle_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Isaac_Triangle()"
#endif

INTEGER(I4B), PARAMETER :: max_order = 30
LOGICAL(LGT) :: isok
REAL(DFP) :: xi(max_order + 1, max_order + 1), &
             eta(max_order + 1, max_order + 1), &
             temp(2, 512)
INTEGER(I4B) :: cnt, ii, jj
INTEGER(I4B) :: nn

nn = 1 + order

CALL RecursiveNode2D_(order=order, ipType=ipType, domain="UNIT", &
                      alpha=alpha, beta=beta, lambda=lambda, ans=temp, &
                      nrow=nrow, ncol=ncol)

isok = PRESENT(xij)
IF (isok) nrow = SIZE(xij, 1)

!! convert from rPoints to xi and eta
cnt = 0
xi(1:nn, 1:nn) = math%zero
eta(1:nn, 1:nn) = math%zero

DO ii = 1, nn
  DO jj = 1, nn + 1 - ii
    cnt = cnt + 1
    xi(ii, jj) = temp(1, cnt)
    eta(ii, jj) = temp(2, cnt)
  END DO
END DO

isok = layout .EQ. "VEFC"
IF (isok) THEN
  CALL IJ2VEFC_Triangle(xi=xi, eta=eta, temp=temp, order=order, N=ncol)

  IF (PRESENT(xij)) THEN
    CALL FromUnitTriangle2Triangle_( &
      xin=temp(:, 1:ncol), ans=ans, nrow=nrow, ncol=ncol, x1=xij(:, 1), &
      x2=xij(:, 2), x3=xij(:, 3))
    RETURN
  END IF

  ans(1:nrow, 1:ncol) = temp(1:nrow, 1:ncol)
  RETURN
END IF

#ifdef DEBUG_VER
CALL AssertError1(math%no, myName, modName, __LINE__, &
                  "Only layout=VEFC is allowed, found layout is "//layout)
#endif
END PROCEDURE Isaac_Triangle_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE IJ2VEFC_Triangle
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "IJ2VEFC_Triangle()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: cnt, m, ii, jj, ll, llt, llr

!! order 0 has one point
isok = order .EQ. 0_I4B
IF (isok) THEN
  temp(1, 1) = xi(1, 1)
  temp(2, 1) = eta(1, 1)
  RETURN
END IF

cnt = 0
m = order
llt =INT((m - 1) / 3)
llr = MOD(m - 1, 3)
DO ll = 0, llt
  !! v1
  cnt = cnt + 1
  ii = 1 + ll
  jj = 1 + ll
  temp(1, cnt) = xi(ii, jj)
  temp(2, cnt) = eta(ii, jj)
  !! v2
  cnt = cnt + 1
  ii = m + 1 - 2 * ll
  jj = 1 + ll
  temp(1, cnt) = xi(ii, jj)
  temp(2, cnt) = eta(ii, jj)
  !! v3
  cnt = cnt + 1
  ii = 1 + ll
  jj = m + 1 - 2 * ll
  temp(1, cnt) = xi(ii, jj)
  temp(2, cnt) = eta(ii, jj)
  !! nodes on edge 12
  jj = ll + 1
  DO ii = 2 + ll, m - 2 * ll
    cnt = cnt + 1
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
  END DO
  !! nodes on edge 23
  DO jj = 2 + ll, m - 2 * ll
    cnt = cnt + 1
    ii = m - ll + 2 - jj
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
  END DO
  !! nodes on edge 31
  ii = ll + 1
  DO jj = m - 2 * ll, 2 + ll, -1
    cnt = cnt + 1
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
  END DO
  !! internal nodes
END DO

isok = llr .EQ. 2_I4B
IF (isok) THEN
  !! a internal point
  cnt = cnt + 1
  ll = llt + 1
  ii = 1 + ll
  jj = 1 + ll
  temp(1, cnt) = xi(ii, jj)
  temp(2, cnt) = eta(ii, jj)
END IF

#ifdef DEBUG_VER
isok = cnt .EQ. N
CALL AssertError1(isok, myName, modName, __LINE__, &
                  "cnt="//ToString(cnt)//" not equal to total DOF, N="// &
                  ToString(N))
#endif

END PROCEDURE IJ2VEFC_Triangle

!----------------------------------------------------------------------------
!                                               InterpolationPoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Triangle
INTEGER(I4B) :: nrow, ncol

IF (PRESENT(xij)) THEN
  nrow = SIZE(xij, 1)
ELSE
  nrow = 2
END IF

SELECT CASE (ipType)
CASE (ipopt%Center)
  ncol = 1

CASE (ipopt%Feket, ipopt%Hesthaven, ipopt%ChenBabuska)
  ! These points are not available.
  ncol = 0

CASE DEFAULT
  ncol = LagrangeDOF_Triangle(order=order)

END SELECT

ALLOCATE (ans(nrow, ncol))

CALL InterpolationPoint_Triangle_( &
  order=order, ipType=ipType, ans=ans, &
  nrow=nrow, ncol=ncol, xij=xij, alpha=alpha, &
  beta=beta, lambda=lambda, layout=layout)

END PROCEDURE InterpolationPoint_Triangle

!----------------------------------------------------------------------------
!                                               InterpolationPoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Triangle_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "InterpolationPoint_Triangle_()"
#endif

SELECT CASE (ipType)
CASE (ipopt%Center)
  IF (PRESENT(xij)) THEN
    nrow = SIZE(xij, 1)
    ncol = 1
    ans(1:nrow, ncol) = (xij(1:nrow, 1) + xij(1:nrow, 2) &
                         + xij(1:nrow, 3)) / math%three
  ELSE
    nrow = 2
    ncol = 1
    ans(1, 1) = math%one / math%three
    ans(2, 1) = math%one / math%three
  END IF

CASE (ipopt%Equidistance)
  CALL EquidistancePoint_Triangle_(xij=xij, order=order, ans=ans, &
                                   nrow=nrow, ncol=ncol)

CASE (ipopt%BlythPozLegendre)
  CALL BlythPozrikidis_Triangle_( &
    order=order, ans=ans, nrow=nrow, ncol=ncol, &
    ipType=ipopt%GaussLegendreLobatto, layout="VEFC", xij=xij, &
    alpha=alpha, beta=beta, lambda=lambda)

CASE (ipopt%BlythPozChebyshev)
  CALL BlythPozrikidis_Triangle_( &
    order=order, ipType=ipopt%GaussChebyshevLobatto, &
    layout="VEFC", xij=xij, alpha=alpha, beta=beta, lambda=lambda, &
    ans=ans, nrow=nrow, ncol=ncol)

CASE (ipopt%IsaacLegendre, ipopt%GaussLegendreLobatto)
  CALL Isaac_Triangle_( &
    order=order, ipType=ipopt%GaussLegendreLobatto, &
    layout="VEFC", xij=xij, alpha=alpha, beta=beta, lambda=lambda, &
    ans=ans, nrow=nrow, ncol=ncol)

CASE (ipopt%IsaacChebyshev, ipopt%GaussChebyshevLobatto)
  CALL Isaac_Triangle_( &
    order=order, ipType=ipopt%GaussChebyshevLobatto, &
    layout="VEFC", xij=xij, alpha=alpha, beta=beta, lambda=lambda, &
    ans=ans, nrow=nrow, ncol=ncol)

CASE (ipopt%Feket, ipopt%Hesthaven, ipopt%ChenBabuska)
  nrow = 2
  IF (PRESENT(xij)) nrow = SIZE(xij, 1)
  ncol = 0

#ifdef DEBUG_VER
  CALL AssertError1(math%no, myName, modName, __LINE__, &
                    "Feket, Hesthaven, ChenBabuska nodes not available")
#endif

CASE DEFAULT
  CALL Isaac_Triangle_(order=order, ipType=ipType, layout="VEFC", &
                       xij=xij, alpha=alpha, beta=beta, lambda=lambda, &
                       ans=ans, nrow=nrow, ncol=ncol)
END SELECT

END PROCEDURE InterpolationPoint_Triangle_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods

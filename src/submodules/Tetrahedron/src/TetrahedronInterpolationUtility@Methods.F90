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

SUBMODULE(TetrahedronInterpolationUtility) Methods
USE BaseMethod
USE Tetrahedron_QuadraturePoint_Solin, ONLY: MAX_ORDER_TETRAHEDRON_SOLIN, &
                                             QuadratureNumberTetrahedronSolin, QuadratureOrderTetrahedronSolin, &
                                             QuadraturePointTetrahedronSolin

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                 RefElemDomain_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE RefElemDomain_Tetrahedron
SELECT CASE (UpperCase(baseContinuity))
CASE ("H1")
  SELECT CASE (UpperCase(baseInterpol))
  CASE ("LAGRANGEPOLYNOMIAL", "LAGRANGE", "LAGRANGEINTERPOLATION")
    ans = "UNIT"
  CASE ("SERENDIPITYPOLYNOMIAL", "SERENDIPITY", "SERENDIPITYINTERPOLATION")
    ans = "UNIT"
  CASE ("HERMITPOLYNOMIAL", "HERMIT", "HERMITINTERPOLATION")
    ans = "UNIT"
  CASE ( &
    & "HIERARCHICALPOLYNOMIAL", &
    & "HIERARCHY", &
    & "HEIRARCHICALPOLYNOMIAL", &
    & "HEIRARCHY", &
    & "HIERARCHYINTERPOLATION", &
    & "HEIRARCHYINTERPOLATION")
    ans = "BIUNIT"
  CASE ("ORTHOGONALPOLYNOMIAL", "ORTHOGONAL", "ORTHOGONALINTERPOLATION")
    ans = "BIUNIT"
  CASE DEFAULT
    CALL Errormsg(&
      & msg = "No case found for given baseInterpol="//TRIM(baseInterpol), &
      & file = __FILE__, &
      & line = __LINE__,&
      & routine = "RefElemDomain_Tetrahedron()", &
      & unitno = stderr)
  END SELECT
CASE DEFAULT
  CALL Errormsg(&
    & msg = "No case found for given baseContinuity="//TRIM(baseContinuity), &
    & file = __FILE__, &
    & line = __LINE__,&
    & routine = "RefElemDomain_Tetrahedron()", &
    & unitno = stderr)
END SELECT
END PROCEDURE RefElemDomain_Tetrahedron

!----------------------------------------------------------------------------
!                                                   GetVertexDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetVertexDOF_Tetrahedron
ans = 4
END PROCEDURE GetVertexDOF_Tetrahedron

!----------------------------------------------------------------------------
!                                                   GetEdgeDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeDOF_Tetrahedron1
ans = pe1 + pe2 + pe3 + pe4 + pe5 + pe6 - 6_I4B
END PROCEDURE GetEdgeDOF_Tetrahedron1

!----------------------------------------------------------------------------
!                                                     GetEdgeDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeDOF_Tetrahedron2
ans = GetEdgeDOF_Tetrahedron1(p, p, p, p, p, p)
END PROCEDURE GetEdgeDOF_Tetrahedron2

!----------------------------------------------------------------------------
!                                                   GetFacetDOF_Tetrahedron1
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFacetDOF_Tetrahedron1
ans = (ps1 - 1) * (ps1 - 2) / 2 &
      + (ps2 - 1) * (ps2 - 2) / 2 &
      + (ps3 - 1) * (ps3 - 2) / 2 &
      + (ps4 - 1) * (ps4 - 2) / 2
END PROCEDURE GetFacetDOF_Tetrahedron1

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFacetDOF_Tetrahedron2
ans = GetFacetDOF_Tetrahedron1(p, p, p, p)
END PROCEDURE GetFacetDOF_Tetrahedron2

!----------------------------------------------------------------------------
!                                                     GetCellDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetCellDOF_Tetrahedron1
ans = (p - 1) * (p - 2) * (p - 3) / 6_I4B
END PROCEDURE GetCellDOF_Tetrahedron1

!----------------------------------------------------------------------------
!                                               EdgeConnectivity_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE EdgeConnectivity_Tetrahedron
ans(:, 1) = [1, 2]
ans(:, 2) = [1, 3]
ans(:, 3) = [1, 4]
ans(:, 4) = [2, 3]
ans(:, 5) = [2, 4]
ans(:, 6) = [3, 4]
END PROCEDURE EdgeConnectivity_Tetrahedron

!----------------------------------------------------------------------------
!                                               FacetConnectivity_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetConnectivity_Tetrahedron
! All the basis families use the mesh order, see
! ReferenceTetrahedron_Method:GetFaceConnectivity_Tetrahedron
ans(:, 1) = [1, 3, 2]
ans(:, 2) = [1, 2, 4]
ans(:, 3) = [1, 4, 3]
ans(:, 4) = [2, 3, 4]
END PROCEDURE FacetConnectivity_Tetrahedron

!----------------------------------------------------------------------------
!                                                LagrangeDegree_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDegree_Tetrahedron
INTEGER(I4B) :: nrow, ncol
nrow = LagrangeDOF_Tetrahedron(order=order)
ncol = 3
ALLOCATE (ans(nrow, ncol))
CALL LagrangeDegree_Tetrahedron_(order=order, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE LagrangeDegree_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDegree_Tetrahedron_
INTEGER(I4B) :: ii, jj, kk, ll

nrow = LagrangeDOF_Tetrahedron(order=order)
ncol = 3

ll = 0
DO kk = 0, order
  DO jj = 0, order
    DO ii = 0, order
      IF (ii + jj + kk .LE. order) THEN
        ll = ll + 1
        ans(ll, 1) = ii
        ans(ll, 2) = jj
        ans(ll, 3) = kk
      END IF
    END DO
  END DO
END DO

END PROCEDURE LagrangeDegree_Tetrahedron_

!----------------------------------------------------------------------------
!                                                    LagrangeDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDOF_Tetrahedron
ans = (order + 1) * (order + 2) * (order + 3) / 6_I4B
END PROCEDURE LagrangeDOF_Tetrahedron

!----------------------------------------------------------------------------
!                                                    GetTotalDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalDOF_Tetrahedron
ans = (order + 1) * (order + 2) * (order + 3) / 6_I4B
END PROCEDURE GetTotalDOF_Tetrahedron

!----------------------------------------------------------------------------
!                                                  GetTotalInDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalInDOF_Tetrahedron
ans = (order - 1) * (order - 2) * (order - 3) / 6_I4B
END PROCEDURE GetTotalInDOF_Tetrahedron

!----------------------------------------------------------------------------
!                                                  LagrangeInDOF_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeInDOF_Tetrahedron
ans = MAX(0_I4B, (order - 1) * (order - 2) * (order - 3) / 6_I4B)
END PROCEDURE LagrangeInDOF_Tetrahedron

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Tetrahedron
INTEGER(I4B) :: nrow, ncol
ncol = SIZE(n=order, d=3)
ALLOCATE (ans(3, ncol))
CALL EquidistancePoint_Tetrahedron_(order=order, xij=xij, ans=ans, &
                                    nrow=nrow, ncol=ncol)
END PROCEDURE EquidistancePoint_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Tetrahedron_
CALL InterpolationPoint_Tetrahedron_(order=order, ipType=Equidistance, &
                                     layout="VEFC", xij=xij, ans=ans, &
                                     nrow=nrow, ncol=ncol)
END PROCEDURE EquidistancePoint_Tetrahedron_

!----------------------------------------------------------------------------
!                                            EquidistanceInPoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistanceInPoint_Tetrahedron
INTEGER(I4B) :: ii, jj
REAL(DFP), ALLOCATABLE :: ans0(:, :)
ans0 = EquidistancePoint_Tetrahedron(order=order, xij=xij)
ii = LagrangeDOF_Tetrahedron(order)
jj = LagrangeInDOF_Tetrahedron(order)
CALL Reallocate(ans, 3, jj)
ans = ans0(1:3, ii - jj + 1:)
IF (ALLOCATED(ans0)) DEALLOCATE (ans0)
END PROCEDURE EquidistanceInPoint_Tetrahedron

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Tetrahedron
INTEGER(I4B) :: nrow, ncol
ncol = SIZE(n=order, d=3)
ALLOCATE (ans(3, ncol))
CALL InterpolationPoint_Tetrahedron_(order=order, ipType=ipType, &
                                     layout=layout, xij=xij, alpha=alpha, &
                                     beta=beta, lambda=lambda, &
                                     ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE InterpolationPoint_Tetrahedron

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Tetrahedron_
SELECT CASE (ipType)
CASE (BlythPozLegendre)
  CALL BlythPozrikidis_Tetrahedron_( &
    order=order, ipType=GaussLegendreLobatto, layout=layout, xij=xij, &
    alpha=alpha, beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE (BlythPozChebyshev)
  CALL BlythPozrikidis_Tetrahedron_( &
    order=order, ipType=GaussChebyshevLobatto, layout=layout, xij=xij, &
    alpha=alpha, beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE (IsaacLegendre)
  CALL Isaac_Tetrahedron( &
    order=order, ipType=GaussLegendreLobatto, layout=layout, xij=xij, &
    alpha=alpha, beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE (IsaacChebyshev)
  CALL Isaac_Tetrahedron( &
    order=order, ipType=GaussChebyshevLobatto, layout=layout, xij=xij, &
    alpha=alpha, beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)

CASE DEFAULT
  CALL Isaac_Tetrahedron( &
    order=order, ipType=ipType, layout=layout, xij=xij, &
    alpha=alpha, beta=beta, lambda=lambda, ans=ans, nrow=nrow, ncol=ncol)
END SELECT
END PROCEDURE InterpolationPoint_Tetrahedron_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron1
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Tetrahedron1_(order=order, i=i, xij=xij, ans=ans, &
                                 tsize=tsize)
END PROCEDURE LagrangeCoeff_Tetrahedron1

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron2
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Tetrahedron2_(order=order, i=i, v=v, &
                                 isVandermonde=.TRUE., ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Tetrahedron2

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron3
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Tetrahedron3_(order=order, i=i, v=v, ipiv=ipiv, &
                                 ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Tetrahedron3

!----------------------------------------------------------------------------
!                                                    LagrangeCoeff_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron4
INTEGER(I4B) :: nrow, ncol

CALL LagrangeCoeff_Tetrahedron4_(order=order, xij=xij, basisType=basisType, &
                                 refTetrahedron=refTetrahedron, alpha=alpha, &
                                 beta=beta, lambda=lambda, &
                                 ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE LagrangeCoeff_Tetrahedron4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron1_
REAL(DFP), DIMENSION(SIZE(xij, 2), SIZE(xij, 2)) :: V
INTEGER(I4B), DIMENSION(SIZE(xij, 2)) :: ipiv
INTEGER(I4B) :: info, nrow, ncol

tsize = SIZE(xij, 2)

ipiv = 0_I4B; ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP

CALL LagrangeVandermonde_(order=order, xij=xij, elemType=Tetrahedron, &
                          ans=V, nrow=nrow, ncol=ncol)

CALL GetLU(A=V, IPIV=ipiv, info=info)

CALL LUSolve(A=V, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Tetrahedron1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron2_
REAL(DFP), DIMENSION(SIZE(v, 1), SIZE(v, 2)) :: vtemp
INTEGER(I4B), DIMENSION(SIZE(v, 1)) :: ipiv
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

vtemp = v; ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP; ipiv = 0_I4B
CALL GetLU(A=vtemp, IPIV=ipiv, info=info)
CALL LUSolve(A=vtemp, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Tetrahedron2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron3_
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP
CALL LUSolve(A=v, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Tetrahedron3_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Tetrahedron4_
INTEGER(I4B) :: basisType0
CHARACTER(:), ALLOCATABLE :: aname

basisType0 = input(default=Monomial, option=basisType)
nrow = SIZE(xij, 2)
ncol = nrow

SELECT CASE (basisType0)
CASE (Monomial)
  CALL LagrangeVandermonde_(order=order, xij=xij, ans=ans, nrow=nrow, &
                            ncol=ncol, elemType=Tetrahedron)

CASE (Heirarchical)
  aname = Input(default="UNIT", option=refTetrahedron)

  ans(1:nrow, 1:ncol) = HeirarchicalBasis_Tetrahedron(order=order, xij=xij, &
                                                      refTetrahedron=aname)

CASE DEFAULT
  aname = Input(default="UNIT", option=refTetrahedron)

  ans(1:nrow, 1:ncol) = OrthogonalBasis_Tetrahedron(order=order, xij=xij, &
                                                    refTetrahedron=aname)

END SELECT

CALL GetInvMat(ans(1:nrow, 1:ncol))

END PROCEDURE LagrangeCoeff_Tetrahedron4_

!----------------------------------------------------------------------------
!                                                 BlythPozrikidis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BlythPozrikidis_Tetrahedron
INTEGER(I4B) :: nrow, ncol

ncol = SIZE(n=order, d=3)
ALLOCATE (ans(3, ncol))
CALL BlythPozrikidis_Tetrahedron_( &
  order=order, ipType=ipType, ans=ans, nrow=nrow, ncol=ncol, &
  layout=layout, xij=xij, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE BlythPozrikidis_Tetrahedron

!----------------------------------------------------------------------------
!                                                BlythPozrikidis_Tetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE BlythPozrikidis_Tetrahedron_
REAL(DFP), PARAMETER :: x(2) = [0.0_DFP, 1.0_DFP]

REAL(DFP), DIMENSION(order + 1, order + 1, order + 1) :: xi, eta, zeta
REAL(DFP) :: v(order + 1), bary(4)
REAL(DFP), ALLOCATABLE :: xin(:, :)
INTEGER(I4B) :: cnt, ii, jj, kk, m, indx(4), tsize
LOGICAL(LGT) :: active(4)

nrow = 3
ncol = SIZE(n=order, d=3)

CALL InterpolationPoint_Line_(order=order, ipType=ipType, xij=x, &
                              layout="INCREASING", lambda=lambda, &
                              beta=beta, alpha=alpha, ans=v, tsize=tsize)

xi = 0.0_DFP
eta = 0.0_DFP
zeta = 0.0_DFP
cnt = 0

DO ii = 0, order
  DO jj = 0, order - ii
    DO kk = 0, order - ii - jj
      indx = [ii, jj, kk, order - ii - jj - kk]
      active = indx .GT. 0
      ! for order 0 all indices are 0, and the node is the centroid
      IF (order .EQ. 0) active = .TRUE.
      m = COUNT(active)

      bary = v(indx + 1)
      bary = MERGE(bary + (1.0_DFP - SUM(bary, mask=active)) / m, &
                   0.0_DFP, active)

      cnt = cnt + 1
      ans(1:3, cnt) = bary(1:3)
      xi(ii + 1, jj + 1, kk + 1) = bary(1)
      eta(ii + 1, jj + 1, kk + 1) = bary(2)
      zeta(ii + 1, jj + 1, kk + 1) = bary(3)
    END DO
  END DO
END DO

IF (layout .EQ. "VEFC") THEN
  CALL IJK2VEFC_Tetrahedron(xi=xi, eta=eta, zeta=zeta, temp=ans, &
                            order=order, N=ncol)
END IF

IF (PRESENT(xij)) THEN
  ! xin is a copy, so that it does not alias ans
  xin = ans(1:3, 1:ncol)
  CALL FromUnitTetrahedron2Tetrahedron_( &
    xin=xin, x1=xij(:, 1), x2=xij(:, 2), x3=xij(:, 3), x4=xij(:, 4), &
    ans=ans, nrow=nrow, ncol=ncol)
END IF
END PROCEDURE BlythPozrikidis_Tetrahedron_

!----------------------------------------------------------------------------
!                                                         Isaac_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Isaac_Tetrahedron
! CHARACTER(*), PARAMETER :: myName = "Isaac_Tetrahedron"

REAL(DFP), DIMENSION(order + 1, order + 1, order + 1) :: xi, eta, zeta
REAL(DFP), ALLOCATABLE :: xin(:, :)

INTEGER(I4B) :: cnt, ii, jj, kk

ncol = SIZE(n=order, d=3)
nrow = 3

CALL RecursiveNode3D_(order=order, ipType=ipType, domain="UNIT", &
                      alpha=alpha, beta=beta, lambda=lambda, ans=ans, &
                      nrow=nrow, ncol=ncol)

! CALL Reallocate(ans, nsd, N)
! CALL Reallocate(temp, nrow, ncol)

!! convert from rPoints to xi and eta
cnt = 0
xi = 0.0_DFP
eta = 0.0_DFP
zeta = 0.0_DFP

DO ii = 0, order
  DO jj = 0, order
    DO kk = 0, order
      IF (ii + jj + kk .LE. order) THEN
        cnt = cnt + 1
        xi(ii + 1, jj + 1, kk + 1) = ans(1, cnt)
        eta(ii + 1, jj + 1, kk + 1) = ans(2, cnt)
        zeta(ii + 1, jj + 1, kk + 1) = ans(3, cnt)
      END IF
    END DO
  END DO
END DO

IF (layout .EQ. "VEFC") THEN
  CALL IJK2VEFC_Tetrahedron(xi=xi, eta=eta, zeta=zeta, temp=ans, &
                            order=order, N=ncol)
END IF

IF (PRESENT(xij)) THEN
  ! map the unit points to xij; xin is a copy, so that it does not alias ans
  xin = ans(1:3, 1:ncol)
  CALL FromUnitTetrahedron2Tetrahedron_(xin=xin, &
                                        x1=xij(:, 1), x2=xij(:, 2), &
                                        x3=xij(:, 3), x4=xij(:, &
                                        4), ans=ans, &
                                        nrow=nrow, ncol=ncol)
END IF

END PROCEDURE Isaac_Tetrahedron

!----------------------------------------------------------------------------
!                                                      IJK2VEFC_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE IJK2VEFC_Tetrahedron
INTEGER(I4B) :: indof, ii, cnt, jj, kk, ll
REAL(DFP) :: x(3)
INTEGER(I4B), PARAMETER :: nrow = 3

REAL(DFP), DIMENSION(3, (order + 1) * (order + 2) / 2) :: temp_face_in
REAL(DFP), DIMENSION(order + 1, order + 1) :: xi2, eta2, zeta2

SELECT CASE (order)
CASE (0)
  x = [xi(1, 1, 1), eta(1, 1, 1), zeta(1, 1, 1)]
  temp(1:nrow, 1) = x
CASE (1)
  !  | 0 | 0 | 0 |
  !  | 0 | 0 | 1 |
  !  | 0 | 1 | 0 |
  !  | 1 | 0 | 0 |
  x = [xi(1, 1, 1), eta(1, 1, 1), zeta(1, 1, 1)]
  temp(1:nrow, 1) = x

  x = [xi(order + 1, 1, 1), eta(order + 1, 1, 1), zeta(order + 1, 1, 1)]
  temp(1:nrow, 2) = x

  x = [xi(1, order + 1, 1), eta(1, order + 1, 1), zeta(1, order + 1, 1)]
  temp(1:nrow, 3) = x

  x = [xi(1, 1, order + 1), eta(1, 1, order + 1), zeta(1, 1, order + 1)]
  temp(1:nrow, 4) = x

CASE (2)
  ! | 0 | 0 | 0 |
  ! | 0 | 0 | 0.5 |
  ! | 0 | 0 | 1 |
  ! | 0 | 0.5 | 0 |
  ! | 0 | 0.5 | 0.5 |
  ! | 0 | 1 | 0 |
  ! | 0.5 | 0 | 0 |
  ! | 0.5 | 0 | 0.5 |
  ! | 0.5 | 0.5 | 0 |
  ! | 1 | 0 | 0 |

  ! four vertex
  x = [xi(1, 1, 1), eta(1, 1, 1), zeta(1, 1, 1)]
  temp(1:nrow, 1) = x

  x = [xi(order + 1, 1, 1), eta(order + 1, 1, 1), zeta(order + 1, 1, 1)]
  temp(1:nrow, 2) = x

  x = [xi(1, order + 1, 1), eta(1, order + 1, 1), zeta(1, order + 1, 1)]
  temp(1:nrow, 3) = x

  x = [xi(1, 1, order + 1), eta(1, 1, order + 1), zeta(1, 1, order + 1)]
  temp(1:nrow, 4) = x

  ! edge1 x
  x = [xi(2, 1, 1), eta(2, 1, 1), zeta(2, 1, 1)]
  temp(1:nrow, 5) = x

  ! edge2 y
  x = [xi(1, 2, 1), eta(1, 2, 1), zeta(1, 2, 1)]
  temp(1:nrow, 6) = x

  ! edge3 z
  x = [xi(1, 1, 2), eta(1, 1, 2), zeta(1, 1, 2)]
  temp(1:nrow, 7) = x

  ! edge4 xy
  x = [xi(2, 2, 1), eta(2, 2, 1), zeta(2, 2, 1)]
  temp(1:nrow, 8) = x

  ! edge5, xz
  x = [xi(2, 1, 2), eta(2, 1, 2), zeta(2, 1, 2)]
  temp(1:nrow, 9) = x

  ! edge6, yz
  x = [xi(1, 2, 2), eta(1, 2, 2), zeta(1, 2, 2)]
  temp(1:nrow, 10) = x

CASE (3)
  ! | 0 | 0 | 0 |
  ! | 0 | 0 | 0.33333 |
  ! | 0 | 0 | 0.66667 |
  ! | 0 | 0 | 1 |
  ! | 0 | 0.33333 | 0 |
  ! | 0 | 0.33333 | 0.33333 |
  ! | 0 | 0.33333 | 0.66667 |
  ! | 0 | 0.66667 | 0 |
  ! | 0 | 0.66667 | 0.33333 |
  ! | 0 | 1 | 0 |
  ! | 0.33333 | 0 | 0 |
  ! | 0.33333 | 0 | 0.33333 |
  ! | 0.33333 | 0 | 0.66667 |
  ! | 0.33333 | 0.33333 | 0 |
  ! | 0.33333 | 0.33333 | 0.33333 |
  ! | 0.33333 | 0.66667 | 0 |
  ! | 0.66667 | 0 | 0 |
  ! | 0.66667 | 0 | 0.33333 |
  ! | 0.66667 | 0.33333 | 0 |
  ! | 1 | 0 | 0 |

  ! four vertex
  x = [xi(1, 1, 1), eta(1, 1, 1), zeta(1, 1, 1)]
  temp(1:nrow, 1) = x

  x = [xi(order + 1, 1, 1), eta(order + 1, 1, 1), zeta(order + 1, 1, 1)]
  temp(1:nrow, 2) = x

  x = [xi(1, order + 1, 1), eta(1, order + 1, 1), zeta(1, order + 1, 1)]
  temp(1:nrow, 3) = x

  x = [xi(1, 1, order + 1), eta(1, 1, order + 1), zeta(1, 1, order + 1)]
  temp(1:nrow, 4) = x

  cnt = 4
  ! edge1 x
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1 + ii, 1, 1), eta(1 + ii, 1, 1), zeta(1 + ii, 1, 1)]
    temp(1:nrow, cnt) = x
  END DO

  ! edge2 y
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1, 1 + ii, 1), eta(1, 1 + ii, 1), zeta(1, 1 + ii, 1)]
    temp(1:nrow, cnt) = x
  END DO

  ! edge3 z
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1, 1, 1 + ii), eta(1, 1, 1 + ii), zeta(1, 1, 1 + ii)]
    temp(1:nrow, cnt) = x
  END DO

  ! edge4 xy
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(4 - ii, 1 + ii, 1), eta(4 - ii, 1 + ii, 1), &
         zeta(4 - ii, 1 + ii, 1)]
    temp(1:nrow, cnt) = x
  END DO

  ! edge5, xz
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(4 - ii, 1, ii + 1), eta(4 - ii, 1, ii + 1), &
         zeta(4 - ii, 1, ii + 1)]
    temp(1:nrow, cnt) = x
  END DO
  ! edge6, yz
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1, 4 - ii, ii + 1), eta(1, 4 - ii, ii + 1), &
         zeta(1, 4 - ii, ii + 1)]
    temp(1:nrow, cnt) = x

  END DO

  ! facet 1, z = 0
  cnt = cnt + 1
  x = [xi(2, 2, 1), eta(2, 2, 1), zeta(2, 2, 1)]
  temp(1:nrow, cnt) = x

  ! facet 2, y = 0
  cnt = cnt + 1
  x = [xi(2, 1, 2), eta(2, 1, 2), zeta(2, 1, 2)]
  temp(1:nrow, cnt) = x

  ! facet 3, x = 0
  cnt = cnt + 1
  x = [xi(1, 2, 2), eta(1, 2, 2), zeta(1, 2, 2)]
  temp(1:nrow, cnt) = x

  ! facet 4, x + y + z = 1
  cnt = cnt + 1
  x = [xi(2, 2, 2), eta(2, 2, 2), zeta(2, 2, 2)]
  temp(1:nrow, cnt) = x

CASE DEFAULT

  ! four vertex
  x = [xi(1, 1, 1), eta(1, 1, 1), zeta(1, 1, 1)]
  temp(1:nrow, 1) = x

  x = [xi(order + 1, 1, 1), eta(order + 1, 1, 1), zeta(order + 1, 1, 1)]
  temp(1:nrow, 2) = x

  x = [xi(1, order + 1, 1), eta(1, order + 1, 1), zeta(1, order + 1, 1)]
  temp(1:nrow, 3) = x

  x = [xi(1, 1, order + 1), eta(1, 1, order + 1), zeta(1, 1, order + 1)]
  temp(1:nrow, 4) = x

  cnt = 4
  ! edge1 x
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1 + ii, 1, 1), eta(1 + ii, 1, 1), zeta(1 + ii, 1, 1)]
    temp(1:nrow, cnt) = x

  END DO
  ! edge2 y
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1, 1 + ii, 1), eta(1, 1 + ii, 1), zeta(1, 1 + ii, 1)]
    temp(1:nrow, cnt) = x

  END DO
  ! edge3 z
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1, 1, 1 + ii), eta(1, 1, 1 + ii), zeta(1, 1, 1 + ii)]
    temp(1:nrow, cnt) = x

  END DO
  ! edge4 xy
  jj = order + 1
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(jj - ii, 1 + ii, 1), eta(jj - ii, 1 + ii, 1), &
         zeta(jj - ii, 1 + ii, 1)]
    temp(1:nrow, cnt) = x
  END DO

  ! edge5, xz
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(jj - ii, 1, ii + 1), eta(jj - ii, 1, ii + 1), &
         zeta(jj - ii, 1, ii + 1)]
    temp(1:nrow, cnt) = x
  END DO

  ! edge6, yz
  DO ii = 1, order - 1
    cnt = cnt + 1
    x = [xi(1, jj - ii, ii + 1), eta(1, jj - ii, ii + 1), &
         zeta(1, jj - ii, ii + 1)]
    temp(1:nrow, cnt) = x
  END DO

  ! Interior nodes of the faces. Each face is numbered as a triangle
  ! whose corners follow the mesh listing (1,3,2), (1,2,4), (1,4,3),
  ! (2,3,4) of GetFaceConnectivity_Tetrahedron. IJK2VEFC_Triangle takes
  ! corner 1 at grid point (1,1), corner 2 at (p+1,1) and corner 3 at
  ! (1,p+1), so a transposed slice swaps corners 2 and 3.
  ! All three coordinates come from the grid: the faces of the inner
  ! layers are not flat, unless the nodes are equidistant.

  ! facet 1, (1,3,2), z = 0
  jj = LagrangeDOF_Triangle(order)
  CALL IJK2VEFC_Triangle(xi=TRANSPOSE(xi(:, :, 1)), &
                         eta=TRANSPOSE(eta(:, :, 1)), &
                         zeta=TRANSPOSE(zeta(:, :, 1)), &
                         temp=temp_face_in, order=order, N=jj)

  kk = LagrangeInDOF_Triangle(order)
  DO ii = jj - kk + 1, jj
    cnt = cnt + 1
    temp(1:nrow, cnt) = temp_face_in(1:nrow, ii)
  END DO

  ! facet 2, (1,2,4), y = 0
  CALL IJK2VEFC_Triangle(xi=xi(:, 1, :), eta=eta(:, 1, :), &
                         zeta=zeta(:, 1, :), temp=temp_face_in, &
                         order=order, N=jj)

  DO ii = jj - kk + 1, jj
    cnt = cnt + 1
    temp(1:nrow, cnt) = temp_face_in(1:nrow, ii)
  END DO

  ! facet 3, (1,4,3), x = 0
  CALL IJK2VEFC_Triangle(xi=TRANSPOSE(xi(1, :, :)), &
                         eta=TRANSPOSE(eta(1, :, :)), &
                         zeta=TRANSPOSE(zeta(1, :, :)), &
                         temp=temp_face_in, order=order, N=jj)
  DO ii = jj - kk + 1, jj
    cnt = cnt + 1
    temp(1:nrow, cnt) = temp_face_in(1:nrow, ii)
  END DO

  ! facet 4, (2,3,4), x + y + z = 1
  ! grid point (a+1, b+1) is the node with j = a and k = b on the face
  ! i + j + k = order, so (1,1) is vertex 2, (order+1,1) is vertex 3 and
  ! (1,order+1) is vertex 4
  xi2 = 0.0_DFP
  eta2 = 0.0_DFP
  zeta2 = 0.0_DFP
  DO kk = 0, order
    DO jj = 0, order - kk
      ii = order - jj - kk
      xi2(jj + 1, kk + 1) = xi(ii + 1, jj + 1, kk + 1)
      eta2(jj + 1, kk + 1) = eta(ii + 1, jj + 1, kk + 1)
      zeta2(jj + 1, kk + 1) = zeta(ii + 1, jj + 1, kk + 1)
    END DO
  END DO

  jj = LagrangeDOF_Triangle(order)
  CALL IJK2VEFC_Triangle(xi=xi2, eta=eta2, zeta=zeta2, temp=temp_face_in, &
                         order=order, N=jj)
  kk = LagrangeInDOF_Triangle(order)
  DO ii = jj - kk + 1, jj
    cnt = cnt + 1
    temp(1:nrow, cnt) = temp_face_in(1:nrow, ii)
  END DO

  jj = LagrangeDOF_Tetrahedron(order)
  kk = LagrangeInDOF_Tetrahedron(order=order)
  CALL IJK2VEFC_Tetrahedron(xi(2:order - 2, 2:order - 2, 2:order - 2), &
                            eta(2:order - 2, 2:order - 2, 2:order - 2), &
                            zeta(2:order - 2, 2:order - 2, 2:order - 2), &
                            temp(:, cnt + 1:), &
                            order - 4, kk)
END SELECT

END PROCEDURE IJK2VEFC_Tetrahedron

!----------------------------------------------------------------------------
!                                                         IJ2VEFC_Triangle
!----------------------------------------------------------------------------

SUBROUTINE IJK2VEFC_Triangle(xi, eta, zeta, temp, order, N)
  REAL(DFP), INTENT(IN) :: xi(:, :)
  REAL(DFP), INTENT(IN) :: eta(:, :)
  REAL(DFP), INTENT(IN) :: zeta(:, :)
  REAL(DFP), INTENT(OUT) :: temp(:, :)
  INTEGER(I4B), INTENT(IN) :: order
  INTEGER(I4B), INTENT(IN) :: N

  INTEGER(I4B) :: cnt, m, ii, jj, kk, ll, llt, llr

  cnt = 0
  m = order
  llt = INT((m - 1) / 3)
  llr = MOD(m - 1, 3)
  DO ll = 0, llt
    ! v1
    cnt = cnt + 1
    ii = 1 + ll; jj = 1 + ll
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
    temp(3, cnt) = zeta(ii, jj)
    ! v2
    cnt = cnt + 1
    ii = m + 1 - 2 * ll; jj = 1 + ll
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
    temp(3, cnt) = zeta(ii, jj)
    ! v3
    cnt = cnt + 1
    ii = 1 + ll; jj = m + 1 - 2 * ll
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
    temp(3, cnt) = zeta(ii, jj)
    ! nodes on edge 12
    jj = ll + 1
    DO ii = 2 + ll, m - 2 * ll
      cnt = cnt + 1
      temp(1, cnt) = xi(ii, jj)
      temp(2, cnt) = eta(ii, jj)
      temp(3, cnt) = zeta(ii, jj)
    END DO
    ! nodes on edge 23
    DO jj = 2 + ll, m - 2 * ll
      cnt = cnt + 1
      ii = m - ll + 2 - jj
      temp(1, cnt) = xi(ii, jj)
      temp(2, cnt) = eta(ii, jj)
      temp(3, cnt) = zeta(ii, jj)
    END DO
    ! nodes on edge 31
    ii = ll + 1
    DO jj = m - 2 * ll, 2 + ll, -1
      cnt = cnt + 1
      temp(1, cnt) = xi(ii, jj)
      temp(2, cnt) = eta(ii, jj)
      temp(3, cnt) = zeta(ii, jj)
    END DO
    ! internal nodes
  END DO

  IF (llr .EQ. 2_I4B) THEN
    ! a internal point
    cnt = cnt + 1
    ll = llt + 1
    ii = 1 + ll; jj = 1 + ll
    temp(1, cnt) = xi(ii, jj)
    temp(2, cnt) = eta(ii, jj)
    temp(3, cnt) = zeta(ii, jj)
  END IF

  IF (cnt .NE. N) THEN
    CALL ErrorMsg( &
      & msg = "cnt="//tostring(cnt)//" not equal to total DOF, N=" &
      & //tostring(N), &
      & file = __FILE__, &
      & routine = "IJ2VEFC_Triangle()", &
      & line = __LINE__, &
      & unitno = stderr)
    RETURN
  END IF

END SUBROUTINE IJK2VEFC_Triangle

!----------------------------------------------------------------------------
!                                                OrthogonalBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasis_Tetrahedron1
INTEGER(I4B) :: nrow, ncol
CALL OrthogonalBasis_Tetrahedron1_(order=order, xij=xij, &
                                   refTetrahedron=refTetrahedron, ans=ans, &
                                   nrow=nrow, ncol=ncol)
END PROCEDURE OrthogonalBasis_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasis_Tetrahedron1_
CHARACTER(20) :: layout
REAL(DFP) :: x(1:3, 1:SIZE(xij, 2))
REAL(DFP) :: P1(SIZE(xij, 2), 0:order)
REAL(DFP) :: Q1(SIZE(xij, 2), 0:order)
REAL(DFP) :: R1(SIZE(xij, 2), 0:order)
REAL(DFP) :: x2(SIZE(xij, 2), 0:order)
REAL(DFP) :: x3(SIZE(xij, 2), 0:order)
INTEGER(I4B) :: cnt
INTEGER(I4B) :: p, q, r, indx(7)

nrow = SIZE(xij, 2)
ncol = (order + 1) * (order + 2) * (order + 3) / 6

layout = TRIM(UpperCase(refTetrahedron))
SELECT CASE (TRIM(layout))
CASE ("BIUNIT")
  x = FromBiUnitTetrahedron2BiUnitHexahedron(xin=xij)
CASE ("UNIT")
  x = FromUnitTetrahedron2BiUnitHexahedron(xin=xij)
END SELECT

DO p = 0, order
  x2(:, p) = 0.5_DFP * (1.0_DFP - x(2, :))
  x3(:, p) = 0.5_DFP * (1.0_DFP - x(3, :))
END DO

! P1 = LegendreEvalAll(n=order, x=x(1, :))
CALL LegendreEvalAll_(n=order, x=x(1, :), ans=P1, nrow=indx(1), ncol=indx(2))

cnt = 0

DO p = 0, order

  Q1 = (x2**p) * JacobiEvalAll( &
       n=order, &
       x=x(2, :), &
       alpha=REAL(2 * p + 1, DFP), &
       beta=0.0_DFP)

  DO q = 0, order - p

    R1 = (x3**(p + q)) * JacobiEvalAll( &
         n=order, &
         x=x(3, :), &
         alpha=REAL(2 * p + 2 * q + 2, DFP), &
         beta=0.0_DFP)

    DO r = 0, order - p - q
      cnt = cnt + 1
      ans(1:nrow, cnt) = P1(1:nrow, p) * Q1(1:nrow, q) * R1(1:nrow, r)
    END DO
  END DO

END DO

END PROCEDURE OrthogonalBasis_Tetrahedron1_

!----------------------------------------------------------------------------
!                                             OrthogonalBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasis_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL OrthogonalBasis_Tetrahedron2_(order=order, x=x, y=y, z=z, &
                                   refTetrahedron=refTetrahedron, ans=ans, &
                                   nrow=nrow, ncol=ncol)
END PROCEDURE OrthogonalBasis_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasis_Tetrahedron2_
CHARACTER(20) :: layout
REAL(DFP) :: x0(SIZE(x)), y0(SIZE(y)), z0(SIZE(z))
REAL(DFP) :: xij(3, SIZE(x) * SIZE(y) * SIZE(z))
INTEGER(I4B) :: ii, jj, cnt, kk
REAL(DFP) :: P1(SIZE(xij, 2), 0:order)
REAL(DFP) :: Q1(SIZE(xij, 2), 0:order)
REAL(DFP) :: R1(SIZE(xij, 2), 0:order)
REAL(DFP) :: x2(SIZE(xij, 2), 0:order)
REAL(DFP) :: x3(SIZE(xij, 2), 0:order)
INTEGER(I4B) :: p, q, r

nrow = SIZE(x) * SIZE(y) * SIZE(z)
ncol = (order + 1) * (order + 2) * (order + 3) / 6

layout = TRIM(UpperCase(refTetrahedron))

SELECT CASE (TRIM(layout))
CASE ("BIUNIT")
  x0 = x
  y0 = y
  z0 = z
CASE ("UNIT")
  x0 = FromUnitLine2BiUnitLine(xin=x)
  y0 = FromUnitLine2BiUnitLine(xin=y)
  z0 = FromUnitLine2BiUnitLine(xin=z)
END SELECT

xij = 0.0_DFP
cnt = 0
DO ii = 1, SIZE(x0)
  DO jj = 1, SIZE(y0)
    DO kk = 1, SIZE(z0)
      cnt = cnt + 1
      xij(1, cnt) = x0(ii)
      xij(2, cnt) = y0(jj)
      xij(3, cnt) = z0(kk)
    END DO
  END DO
END DO

DO p = 0, order
  x2(:, p) = 0.5_DFP * (1.0_DFP - xij(2, :))
  x3(:, p) = 0.5_DFP * (1.0_DFP - xij(3, :))
END DO

P1 = LegendreEvalAll(n=order, x=xij(1, :))

cnt = 0

DO p = 0, order

  Q1 = (x2**p) * JacobiEvalAll( &
    & n = order, &
    & x = xij(2, :), &
    & alpha = REAL(2 * p + 1, DFP), &
    & beta = 0.0_DFP)

  DO q = 0, order - p

    R1 = (x3**(p + q)) * JacobiEvalAll( &
    & n = order, &
    & x = xij(3, :), &
    & alpha = REAL(2 * p + 2 * q + 2, DFP), &
    & beta = 0.0_DFP)

    DO r = 0, order - p - q
      cnt = cnt + 1
      ans(1:nrow, cnt) = P1(:, p) * Q1(:, q) * R1(:, r)
    END DO
  END DO
END DO

END PROCEDURE OrthogonalBasis_Tetrahedron2_

!----------------------------------------------------------------------------
!                                       BarycentricVertexBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricVertexBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL BarycentricVertexBasis_Tetrahedron_(lambda=lambda, ans=ans, &
                                         nrow=nrow, ncol=ncol)
END PROCEDURE BarycentricVertexBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricVertexBasis_Tetrahedron_
INTEGER(I4B) :: ii, jj
nrow = SIZE(lambda, 2)
ncol = 4

DO CONCURRENT(ii=1:nrow, jj=1:ncol)
  ans(ii, jj) = lambda(jj, ii)
END DO
END PROCEDURE BarycentricVertexBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                 BarycentricVertexBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricVertexBasisGradient_Tetrahedron
INTEGER(I4B) :: ii
REAL(DFP) :: eye4_(4, 4)
eye4_ = eye(4_I4B, 1.0_DFP)
DO CONCURRENT(ii=1:SIZE(ans, 1))
  ans(ii, :, :) = eye4_
END DO
END PROCEDURE BarycentricVertexBasisGradient_Tetrahedron

!----------------------------------------------------------------------------
!                                          BarycentricEdgeBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricEdgeBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL BarycentricEdgeBasis_Tetrahedron_(pe1=pe1, pe2=pe2, pe3=pe3, pe4=pe4, &
                                       pe5=pe5, pe6=pe6, lambda=lambda, &
                                       ans=ans, nrow=nrow, &
                                       ncol=ncol, &
                                       edgeOrient=edgeOrient)
END PROCEDURE BarycentricEdgeBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricEdgeBasis_Tetrahedron_
REAL(DFP) :: d_lambda(6 * SIZE(lambda, 2))
REAL(DFP), ALLOCATABLE :: phi(:, :)
INTEGER(I4B) :: maxP, indx(7)

nrow = SIZE(lambda, 2)
ncol = pe1 + pe2 + pe3 + pe4 + pe5 + pe6 - 6

maxP = MAX(pe1 - 2, pe2 - 2, pe3 - 2, pe4 - 2, pe5 - 2, pe6 - 2)

indx(1) = 6 * nrow
ALLOCATE (phi(1:indx(1), 0:maxP))

indx = [0, 1, 2, 3, 4, 5, 6] * nrow

d_lambda(indx(1) + 1:indx(2)) = lambda(2, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(2) + 1:indx(3)) = lambda(3, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(3) + 1:indx(4)) = lambda(4, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(4) + 1:indx(5)) = lambda(3, 1:nrow) - lambda(2, 1:nrow)
d_lambda(indx(5) + 1:indx(6)) = lambda(4, 1:nrow) - lambda(2, 1:nrow)
d_lambda(indx(6) + 1:indx(7)) = lambda(4, 1:nrow) - lambda(3, 1:nrow)

! phi = LobattoKernelEvalAll(n=maxP, x=d_lambda)
CALL LobattoKernelEvalAll_(n=maxP, x=d_lambda, ans=phi, nrow=nrow, ncol=ncol)

! ans = BarycentricEdgeBasis_Tetrahedron2
CALL BarycentricEdgeBasis_Tetrahedron2_(pe1=pe1, pe2=pe2, pe3=pe3, pe4=pe4, &
                                        pe5=pe5, pe6=pe6, lambda=lambda, &
                                        phi=phi, ans=ans, nrow=nrow, &
                                        ncol=ncol, &
                                        edgeOrient=edgeOrient)

DEALLOCATE (phi)

END PROCEDURE BarycentricEdgeBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                          BarycentricEdgeBasis_Tetrahedron2
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricEdgeBasis_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL BarycentricEdgeBasis_Tetrahedron2_(pe1=pe1, pe2=pe2, pe3=pe3, pe4=pe4, &
                                        pe5=pe5, pe6=pe6, lambda=lambda, &
                                        phi=phi, ans=ans, nrow=nrow, &
                                        ncol=ncol, &
                                        edgeOrient=edgeOrient)
END PROCEDURE BarycentricEdgeBasis_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricEdgeBasis_Tetrahedron2_
INTEGER(I4B) :: a, ii, i1, i2, edges(2, 6), orders(6), orient(6), iedge, &
                v1, v2
REAL(DFP) :: temp(SIZE(lambda, 2)), f

nrow = SIZE(lambda, 2)
ncol = pe1 + pe2 + pe3 + pe4 + pe5 + pe6 - 6

! edges (1,2), (1,3), (1,4), (2,3), (2,4), (3,4), the same order as the
! rows of phi
edges = EdgeConnectivity_Tetrahedron(baseInterpol="Lagrange", &
                                     baseContinuity="H1")
orders = [pe1, pe2, pe3, pe4, pe5, pe6]
orient = 1
IF (PRESENT(edgeOrient)) orient = edgeOrient(1:6)

a = 0
i2 = 0
DO iedge = 1, 6
  v1 = edges(1, iedge); v2 = edges(2, iedge)
  temp = lambda(v1, 1:nrow) * lambda(v2, 1:nrow)
  i1 = i2 + 1; i2 = i1 + nrow - 1

  ! a reversed edge changes the sign of the odd kernels,
  ! K_j(-s) = (-1)^j K_j(s)
  DO ii = 1, orders(iedge) - 1
    a = a + 1
    f = REAL(orient(iedge)**(ii - 1), DFP)
    ans(1:nrow, a) = f * temp * phi(i1:i2, ii - 1)
  END DO
END DO

END PROCEDURE BarycentricEdgeBasis_Tetrahedron2_

!----------------------------------------------------------------------------
!                                   BarycentricEdgeBasisGradient_Tetrahedron2
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricEdgeBasisGradient_Tetrahedron2
INTEGER(I4B) :: a, ii, i1, i2, edges(2, 6), orders(6), orient(6), iedge, &
                v1, v2, tPoints
REAL(DFP) :: temp(SIZE(lambda, 2), 6), f

tPoints = SIZE(lambda, 2)
ans = 0.0_DFP
a = 0
i2 = 0
temp(:, 1) = lambda(1, :)
temp(:, 2) = lambda(2, :)
temp(:, 3) = lambda(3, :)
temp(:, 4) = lambda(4, :)

edges = EdgeConnectivity_Tetrahedron(baseInterpol="Lagrange", &
                                     baseContinuity="H1")
orders = [pe1, pe2, pe3, pe4, pe5, pe6]
orient = 1
IF (PRESENT(edgeOrient)) orient = edgeOrient(1:6)

DO iedge = 1, SIZE(edges, 2)
  v1 = edges(1, iedge); v2 = edges(2, iedge)
  temp(:, 5) = temp(:, v1) * temp(:, v2)
  i1 = i2 + 1; i2 = i1 + tPoints - 1
  DO ii = 1, orders(iedge) - 1
    a = a + 1
    ! the whole mode is scaled by orient**(ii - 1), so is its gradient
    f = REAL(orient(iedge)**(ii - 1), DFP)
    temp(:, 6) = temp(:, 5) * dphi(i1:i2, ii - 1)
    ans(:, a, v1) = f * (temp(:, v2) * phi(i1:i2, ii - 1) - temp(:, 6))
    ans(:, a, v2) = f * (temp(:, v1) * phi(i1:i2, ii - 1) + temp(:, 6))
  END DO
END DO
END PROCEDURE BarycentricEdgeBasisGradient_Tetrahedron2

!----------------------------------------------------------------------------
!                                         BarycentricFacetBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricFacetBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL BarycentricFacetBasis_Tetrahedron_(ps1=ps1, ps2=ps2, ps3=ps3, &
                                        ps4=ps4, lambda=lambda, ans=ans, &
                                        nrow=nrow, &
                                        ncol=ncol, &
                                        faceOrient=faceOrient)
END PROCEDURE BarycentricFacetBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricFacetBasis_Tetrahedron_
REAL(DFP) :: d_lambda(6 * SIZE(lambda, 2))
REAL(DFP), ALLOCATABLE :: phi(:, :)

INTEGER(I4B) :: maxP, indx(7)

nrow = SIZE(lambda, 2)
ncol = (ps1 - 1) * (ps1 - 2) / 2 + (ps2 - 1) * (ps2 - 2) / 2 &
       + (ps3 - 1) * (ps3 - 2) / 2 + (ps4 - 1) * (ps4 - 2) / 2

indx(1) = 6 * nrow
maxP = MAX(ps1 - 1, ps2 - 1, ps3 - 1, ps4 - 1)
ALLOCATE (phi(1:indx(1), 0:maxP))

indx = [0, 1, 2, 3, 4, 5, 6] * nrow

d_lambda(indx(1) + 1:indx(2)) = lambda(2, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(2) + 1:indx(3)) = lambda(3, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(3) + 1:indx(4)) = lambda(4, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(4) + 1:indx(5)) = lambda(3, 1:nrow) - lambda(2, 1:nrow)
d_lambda(indx(5) + 1:indx(6)) = lambda(4, 1:nrow) - lambda(2, 1:nrow)
d_lambda(indx(6) + 1:indx(7)) = lambda(4, 1:nrow) - lambda(3, 1:nrow)

! phi = LobattoKernelEvalAll(n=maxP, x=d_lambda)
CALL LobattoKernelEvalAll_(n=maxP, x=d_lambda, ans=phi, nrow=nrow, ncol=ncol)

! ans = BarycentricFacetBasis_Tetrahedron2( &
CALL BarycentricFacetBasis_Tetrahedron2_(ps1=ps1, ps2=ps2, ps3=ps3, &
                                         ps4=ps4, lambda=lambda, phi=phi, &
                                         ans=ans, nrow=nrow, &
                                         ncol=ncol, &
                                         faceOrient=faceOrient)

DEALLOCATE (phi)

END PROCEDURE BarycentricFacetBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                         BarycentricFacetBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricFacetBasis_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL BarycentricFacetBasis_Tetrahedron2_(ps1=ps1, ps2=ps2, ps3=ps3, ps4=ps4, &
                                         lambda=lambda, phi=phi, ans=ans, &
                                         nrow=nrow, &
                                         ncol=ncol, &
                                         faceOrient=faceOrient)
END PROCEDURE BarycentricFacetBasis_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricFacetBasis_Tetrahedron2_
REAL(DFP) :: temp(SIZE(lambda, 2)), f1, f2
INTEGER(I4B) :: facetConn(3, 4), fid, n1, n2, cnt, ps(4), abc(3), &
                i1, i2, j1, j2
REAL(DFP) :: s1, s2

nrow = SIZE(lambda, 2)
ncol = (ps1 - 1) * (ps1 - 2) / 2 + (ps2 - 1) * (ps2 - 2) / 2 &
       + (ps3 - 1) * (ps3 - 2) / 2 + (ps4 - 1) * (ps4 - 2) / 2

! facets in mesh order (1,3,2), (1,2,4), (1,4,3), (2,3,4)
facetConn(1:3, 1:4) = &
  FacetConnectivity_Tetrahedron(baseInterpol="HIERARCHY", baseContinuity="H1")

cnt = 0
ps(1:4) = [ps1, ps2, ps3, ps4]

DO fid = 1, 4
  IF (ps(fid) .LT. 3_I4B) CYCLE

  ! vertices (a, b, c) of the facet in global order
  CALL OrientedFacet_Tetrahedron(facet=facetConn(:, fid), fid=fid, &
                                 faceOrient=faceOrient, abc=abc)

  ! rows of phi for lambda(b) - lambda(a) and lambda(c) - lambda(a)
  CALL KernelRows_Tetrahedron(v1=abc(1), v2=abc(2), nrow=nrow, &
                              i1=i1, i2=i2, sgn=s1)
  CALL KernelRows_Tetrahedron(v1=abc(1), v2=abc(3), nrow=nrow, &
                              i1=j1, i2=j2, sgn=s2)

  temp(1:nrow) = lambda(abc(1), 1:nrow) * lambda(abc(2), 1:nrow) &
                 *lambda(abc(3), 1:nrow)

  ! K_n(-s) = (-1)^n K_n(s)
  DO n1 = 1, ps(fid) - 1
    f1 = s1**(n1 - 1)
    DO n2 = 1, ps(fid) - 1 - n1
      f2 = s2**(n2 - 1)
      cnt = cnt + 1
      ans(1:nrow, cnt) = (f1 * f2) * temp(1:nrow) &
                         *phi(i1:i2, n1 - 1) * phi(j1:j2, n2 - 1)
    END DO
  END DO
END DO

END PROCEDURE BarycentricFacetBasis_Tetrahedron2_

!----------------------------------------------------------------------------
!                                 BarycentricFacetBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricFacetBasisGradient_Tetrahedron2
REAL(DFP) :: temp(SIZE(lambda, 2), 8), f1, f2, g1, g2, s1, s2
INTEGER(I4B) :: tPoints, i1, i2, j1, j2, v1, v2, v3, abc(3)
INTEGER(I4B) :: facetConn(3, 4), fid, n1, n2, cnt, ps(4)

tPoints = SIZE(lambda, 2)

! facets in mesh order (1,3,2), (1,2,4), (1,4,3), (2,3,4)
facetConn = FacetConnectivity_Tetrahedron(baseInterpol="HIERARCHY", &
                                          baseContinuity="H1")

ps(1:4) = [ps1, ps2, ps3, ps4]

ans = 0.0_DFP
cnt = 0
temp(:, 1) = lambda(1, :)
temp(:, 2) = lambda(2, :)
temp(:, 3) = lambda(3, :)
temp(:, 4) = lambda(4, :)

DO fid = 1, 4
  IF (ps(fid) .LT. 3_I4B) CYCLE

  ! vertices (v1, v2, v3) of the facet in global order
  CALL OrientedFacet_Tetrahedron(facet=facetConn(:, fid), fid=fid, &
                                 faceOrient=faceOrient, abc=abc)
  v1 = abc(1)
  v2 = abc(2)
  v3 = abc(3)

  ! rows of phi for lambda(v2) - lambda(v1) and lambda(v3) - lambda(v1)
  CALL KernelRows_Tetrahedron(v1=v1, v2=v2, nrow=tPoints, &
                              i1=i1, i2=i2, sgn=s1)
  CALL KernelRows_Tetrahedron(v1=v1, v2=v3, nrow=tPoints, &
                              i1=j1, i2=j2, sgn=s2)

  temp(:, 5) = temp(:, v1) * temp(:, v2) * temp(:, v3)

  ! K_n(-s) = (-1)^n K_n(s) and K_n'(-s) = (-1)^(n+1) K_n'(s)
  DO n1 = 1, ps(fid) - 1
    f1 = s1**(n1 - 1)
    g1 = s1**n1
    DO n2 = 1, ps(fid) - 1 - n1
      f2 = s2**(n2 - 1)
      g2 = s2**n2
      cnt = cnt + 1
      temp(:, 6) = (f1 * f2) * phi(i1:i2, n1 - 1) * phi(j1:j2, n2 - 1)
      temp(:, 7) = (g1 * f2) * temp(:, 5) * dphi(i1:i2, n1 - 1) &
                   *phi(j1:j2, n2 - 1)
      temp(:, 8) = (f1 * g2) * temp(:, 5) * phi(i1:i2, n1 - 1) &
                   *dphi(j1:j2, n2 - 1)

      ans(:, cnt, v1) = temp(:, v2) * temp(:, v3) * temp(:, 6) &
                        - temp(:, 7) - temp(:, 8)

      ans(:, cnt, v2) = temp(:, v1) * temp(:, v3) * temp(:, 6) &
                        + temp(:, 7)

      ans(:, cnt, v3) = temp(:, v1) * temp(:, v2) * temp(:, 6) &
                        + temp(:, 8)
    END DO
  END DO
END DO
END PROCEDURE BarycentricFacetBasisGradient_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCellBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL BarycentricCellBasis_Tetrahedron_(pb=pb, lambda=lambda, ans=ans, &
                                       nrow=nrow, ncol=ncol)
END PROCEDURE BarycentricCellBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCellBasis_Tetrahedron_
REAL(DFP) :: d_lambda(3 * SIZE(lambda, 2))
REAL(DFP) :: phi(1:3 * SIZE(lambda, 2), 0:pb)
INTEGER(I4B) :: maxP, tPoints, i1, i2

nrow = SIZE(lambda, 2)
ncol = (pb - 1) * (pb - 2) * (pb - 3) / 6_I4B

maxP = SIZE(phi, 2) - 1

i1 = 1
i2 = i1 + nrow - 1
d_lambda(i1:i2) = lambda(2, 1:nrow) - lambda(1, 1:nrow)

i1 = i2 + 1
i2 = i1 + nrow - 1
d_lambda(i1:i2) = lambda(3, 1:nrow) - lambda(1, 1:nrow)

i1 = i2 + 1
i2 = i1 + nrow - 1
d_lambda(i1:i2) = lambda(4, 1:nrow) - lambda(1, 1:nrow)

! phi = LobattoKernelEvalAll(n=maxP, x=d_lambda)
CALL LobattoKernelEvalAll_(n=maxP, x=d_lambda, ans=phi, nrow=nrow, ncol=ncol)

! ans = BarycentricCellBasis_Tetrahedron2( &
CALL BarycentricCellBasis_Tetrahedron2_(pb=pb, lambda=lambda, phi=phi, &
                                        ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE BarycentricCellBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                         BarycentricCellBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCellBasis_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL BarycentricCellBasis_Tetrahedron2_(pb=pb, lambda=lambda, phi=phi, &
                                        ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE BarycentricCellBasis_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCellBasis_Tetrahedron2_
REAL(DFP) :: temp(SIZE(lambda, 2))
INTEGER(I4B) :: i21(2), i31(2), i41(2)
INTEGER(I4B) :: n1, n2, n3, cnt

nrow = SIZE(lambda, 2)
ncol = (pb - 1) * (pb - 2) * (pb - 3) / 6_I4B

i21(1) = 1; i21(2) = nrow
i31 = i21 + nrow
i41 = i31 + nrow

ans = 0.0_DFP
cnt = 0

temp(1:nrow) = lambda(1, 1:nrow) * lambda(2, 1:nrow) &
               *lambda(3, 1:nrow) * lambda(4, 1:nrow)

DO n1 = 1, pb - 1
  DO n2 = 1, pb - 1 - n1
    DO n3 = 1, pb - 1 - n1 - n2
      cnt = cnt + 1
      ans(1:nrow, cnt) = temp &
                         *phi(i21(1):i21(2), n1 - 1) &
                         *phi(i31(1):i31(2), n2 - 1) &
                         *phi(i41(1):i41(2), n3 - 1)
    END DO
  END DO
END DO

END PROCEDURE BarycentricCellBasis_Tetrahedron2_

!----------------------------------------------------------------------------
!                                 BarycentricCellBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCellBasisGradient_Tetrahedron2
REAL(DFP) :: temp(SIZE(lambda, 2), 13)
INTEGER(I4B) :: tPoints
INTEGER(I4B) :: i21(2), i31(2), i41(2)
INTEGER(I4B) :: n1, n2, n3, cnt

tPoints = SIZE(lambda, 2)
i21 = [1, tPoints]
i31 = i21 + tPoints
i41 = i31 + tPoints
ans = 0.0_DFP
cnt = 0

temp(:, 1) = lambda(1, :)
temp(:, 2) = lambda(2, :)
temp(:, 3) = lambda(3, :)
temp(:, 4) = lambda(4, :)
temp(:, 5) = PRODUCT(temp(:, 1:4), dim=2)
temp(:, 6) = PRODUCT(temp(:, [2, 3, 4]), dim=2)
temp(:, 7) = PRODUCT(temp(:, [1, 3, 4]), dim=2)
temp(:, 8) = PRODUCT(temp(:, [1, 2, 4]), dim=2)
temp(:, 9) = PRODUCT(temp(:, [1, 2, 3]), dim=2)

DO n1 = 1, pb - 1
  DO n2 = 1, pb - 1 - n1
    DO n3 = 1, pb - 1 - n1 - n2
      cnt = cnt + 1
      temp(:, 10) = phi(i21(1):i21(2), n1 - 1)  &
                   & *phi(i31(1):i31(2), n2 - 1)  &
                   & *phi(i41(1):i41(2), n3 - 1)

      temp(:, 11) = temp(:, 5) * dphi(i21(1):i21(2), n1 - 1)  &
                   & *phi(i31(1):i31(2), n2 - 1)  &
                   & *phi(i41(1):i41(2), n3 - 1)

      temp(:, 12) = temp(:, 5) * phi(i21(1):i21(2), n1 - 1)  &
                   & *dphi(i31(1):i31(2), n2 - 1)  &
                   & *phi(i41(1):i41(2), n3 - 1)

      temp(:, 13) = temp(:, 5) * phi(i21(1):i21(2), n1 - 1)  &
                   & *phi(i31(1):i31(2), n2 - 1)  &
                   & *dphi(i41(1):i41(2), n3 - 1)

      ans(:, cnt, 1) = temp(:, 6) * temp(:, 10) &
                    &- temp(:, 11) - temp(:, 12) - temp(:, 13)

      ans(:, cnt, 2) = temp(:, 7) * temp(:, 10) + temp(:, 11)
      ans(:, cnt, 3) = temp(:, 8) * temp(:, 10) + temp(:, 12)
      ans(:, cnt, 4) = temp(:, 9) * temp(:, 10) + temp(:, 13)
    END DO
  END DO
END DO

END PROCEDURE BarycentricCellBasisGradient_Tetrahedron2

!----------------------------------------------------------------------------
!                                  BarycentricHeirarchicalBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron1
INTEGER(I4B) :: nrow, ncol
CALL BarycentricHeirarchicalBasis_Tetrahedron1_(order=order, &
                                                pe1=pe1, pe2=pe2, pe3=pe3, &
                                                pe4=pe4, pe5=pe5, &
                                                pe6=pe6, ps1=ps1, &
                                                ps2=ps2, ps3=ps3, ps4=ps4, &
                                                lambda=lambda, ans=ans, &
                                                nrow=nrow, &
                                                ncol=ncol, &
                                                faceOrient=faceOrient, &
                                                edgeOrient=edgeOrient)
END PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron1_
REAL(DFP) :: d_lambda(6 * SIZE(lambda, 2))
INTEGER(I4B) :: maxP, bint, indx(7)
REAL(DFP), ALLOCATABLE :: phi(:, :)
LOGICAL(LGT) :: isok

nrow = SIZE(lambda, 2)
ncol = 0

indx(1) = 6 * nrow
maxP = MAX(pe1 - 2, pe2 - 2, pe3 - 2, pe4 - 2, pe5 - 2, pe6 - 2, &
           ps1 - 1, ps2 - 1, ps3 - 1, ps4 - 1, order)

ALLOCATE (phi(1:indx(1), 0:maxP))

indx = [0, 1, 2, 3, 4, 5, 6] * nrow

d_lambda(indx(1) + 1:indx(2)) = lambda(2, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(2) + 1:indx(3)) = lambda(3, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(3) + 1:indx(4)) = lambda(4, 1:nrow) - lambda(1, 1:nrow)
d_lambda(indx(4) + 1:indx(5)) = lambda(3, 1:nrow) - lambda(2, 1:nrow)
d_lambda(indx(5) + 1:indx(6)) = lambda(4, 1:nrow) - lambda(2, 1:nrow)
d_lambda(indx(6) + 1:indx(7)) = lambda(4, 1:nrow) - lambda(3, 1:nrow)

! phi = LobattoKernelEvalAll(n=maxP, x=d_lambda)
CALL LobattoKernelEvalAll_(n=maxP, x=d_lambda, ans=phi, nrow=indx(1), &
                           ncol=indx(2))

!! Vertex basis function
CALL BarycentricVertexBasis_Tetrahedron_(lambda=lambda, ans=ans, &
                                         nrow=indx(1), &
                                         ncol=bint)

ncol = ncol + bint

!! Edge basis function
indx(1:6) = [pe1, pe2, pe3, pe4, pe5, pe6]
isok = ANY(indx(1:6) .GE. 2_I4B)

IF (isok) THEN
  CALL BarycentricEdgeBasis_Tetrahedron2_(pe1=pe1, pe2=pe2, pe3=pe3, &
                                          pe4=pe4, pe5=pe5, pe6=pe6, &
                                          lambda=lambda, phi=phi, ans=ans(:, &
                                          ncol + 1:), &
                                          nrow=nrow, ncol=bint, &
                                          edgeOrient=edgeOrient)

  ncol = ncol + bint
END IF

!! Facet basis function
indx(1:4) = [ps1, ps2, ps3, ps4]
isok = ANY(indx(1:4) .GE. 3_I4B)
IF (isok) THEN
  CALL BarycentricFacetBasis_Tetrahedron2_(ps1=ps1, ps2=ps2, ps3=ps3, &
                                           ps4=ps4, lambda=lambda, phi=phi, &
                                           ans=ans(:, ncol + 1:), &
                                           nrow=nrow, &
                                           ncol=bint, faceOrient=faceOrient)

  ncol = ncol + bint
END IF

!! Cell basis function
isok = order .GE. 4_I4B
IF (isok) THEN
  CALL BarycentricCellBasis_Tetrahedron2_(pb=order, lambda=lambda, phi=phi, &
                                          ans=ans(:, ncol + 1:), &
                                          nrow=nrow, ncol=bint)

  ncol = ncol + bint
END IF

DEALLOCATE (phi)

END PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron1_

!----------------------------------------------------------------------------
!                                  BarycentricHeirarchicalBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL BarycentricHeirarchicalBasis_Tetrahedron2_(order=order, &
                                                lambda=lambda, ans=ans, &
                                                nrow=nrow, ncol=ncol)
END PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron2_
CALL BarycentricHeirarchicalBasis_Tetrahedron1_(order=order, pe1=order, &
                                                pe2=order, pe3=order, &
                                                pe4=order, pe5=order, &
                                                pe6=order, ps1=order, &
                                                ps2=order, ps3=order, &
                                                ps4=order, lambda=lambda, &
                                                ans=ans, nrow=nrow, &
                                                ncol=ncol)
END PROCEDURE BarycentricHeirarchicalBasis_Tetrahedron2_

!----------------------------------------------------------------------------
!                         BarycentricHeirarchicalBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricHeirarchicalBasisGradient_Tetrahedron1
REAL(DFP) :: phi( &
  & 1:6 * SIZE(lambda, 2), &
  & 0:MAX(  &
  & pe1 - 2, &
  & pe2 - 2, &
  & pe3 - 2, &
  & pe4 - 2, &
  & pe5 - 2, &
  & pe6 - 2, &
  & ps1 - 1, &
  & ps2 - 1, &
  & ps3 - 1, &
  & ps4 - 1, &
  & order &
  & ))
REAL(DFP) :: dphi( &
  & 1:6 * SIZE(lambda, 2), &
  & 0:MAX(  &
  & pe1 - 2, &
  & pe2 - 2, &
  & pe3 - 2, &
  & pe4 - 2, &
  & pe5 - 2, &
  & pe6 - 2, &
  & ps1 - 1, &
  & ps2 - 1, &
  & ps3 - 1, &
  & ps4 - 1, &
  & order &
  & ))
REAL(DFP) :: d_lambda(6 * SIZE(lambda, 2))
INTEGER(I4B) :: a, b, maxP, tPoints, i1, i2

tPoints = SIZE(lambda, 2)
maxP = SIZE(phi, 2) - 1_I4B

i1 = 1
i2 = i1 + tPoints - 1
d_lambda(i1:i2) = lambda(2, :) - lambda(1, :)

i1 = i2 + 1
i2 = i1 + tPoints - 1
d_lambda(i1:i2) = lambda(3, :) - lambda(1, :)

i1 = i2 + 1
i2 = i1 + tPoints - 1
d_lambda(i1:i2) = lambda(4, :) - lambda(1, :)

i1 = i2 + 1
i2 = i1 + tPoints - 1
d_lambda(i1:i2) = lambda(3, :) - lambda(2, :)

i1 = i2 + 1
i2 = i1 + tPoints - 1
d_lambda(i1:i2) = lambda(4, :) - lambda(2, :)

i1 = i2 + 1
i2 = i1 + tPoints - 1
d_lambda(i1:i2) = lambda(4, :) - lambda(3, :)

phi = LobattoKernelEvalAll(n=maxP, x=d_lambda)
dphi = LobattoKernelGradientEvalAll(n=maxP, x=d_lambda)

!! Vertex basis function
ans = 0.0_DFP
ans(:, 1:4, :) = BarycentricVertexBasisGradient_Tetrahedron(lambda=lambda)
b = 4

!! Edge basis function
IF (ANY([pe1, pe2, pe3, pe4, pe5, pe6] .GE. 2_I4B)) THEN
  a = b + 1
  b = a - 1 + pe1 + pe2 + pe3 + pe4 + pe5 + pe6 - 6
  ans(:, a:b, :) = BarycentricEdgeBasisGradient_Tetrahedron2( &
    & pe1 = pe1,  &
    & pe2 = pe2, &
    & pe3 = pe3, &
    & pe4 = pe4, &
    & pe5 = pe5, &
    & pe6 = pe6, &
    & lambda = lambda, &
    & phi = phi,  &
    & dphi = dphi, &
    & edgeOrient = edgeOrient)
END IF

!! Facet basis function
IF (ANY([ps1, ps2, ps3, ps4] .GE. 3_I4B)) THEN
  a = b + 1
  b = a - 1  &
    & + (ps1 - 1_I4B) * (ps1 - 2_I4B) / 2_I4B  &
    & + (ps2 - 1_I4B) * (ps2 - 2_I4B) / 2_I4B  &
    & + (ps3 - 1_I4B) * (ps3 - 2_I4B) / 2_I4B  &
    & + (ps4 - 1_I4B) * (ps4 - 2_I4B) / 2_I4B

  ans(:, a:b, :) = BarycentricFacetBasisGradient_Tetrahedron2( &
    & ps1 = ps1, &
    & ps2 = ps2, &
    & ps3 = ps3, &
    & ps4 = ps4, &
    & lambda = lambda, &
    & phi = phi,  &
    & dphi = dphi,  &
    & faceOrient = faceOrient)
END IF

!! Cell basis function
IF (order .GE. 4_I4B) THEN
  a = b + 1
  b = a - 1 &
    & + (order - 1_I4B) * (order - 2_I4B) * (order - 3_I4B) / 6_I4B

  ans(:, a:b, :) = BarycentricCellBasisGradient_Tetrahedron2( &
    & pb = order, &
    & lambda = lambda, &
    & phi = phi, dphi = dphi)
END IF
END PROCEDURE BarycentricHeirarchicalBasisGradient_Tetrahedron1

!----------------------------------------------------------------------------
!                         BarycentricHeirarchicalBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricHeirarchicalBasisGradient_Tetrahedron2
ans = BarycentricHeirarchicalBasisGradient_Tetrahedron( &
    & order = order,  &
    & pe1 = order,  &
    & pe2 = order,  &
    & pe3 = order,  &
    & pe4 = order,  &
    & pe5 = order,  &
    & pe6 = order,  &
    & ps1 = order, &
    & ps2 = order,  &
    & ps3 = order,  &
    & ps4 = order,  &
    & lambda = lambda  &
    & )
END PROCEDURE BarycentricHeirarchicalBasisGradient_Tetrahedron2

!----------------------------------------------------------------------------
!                                                  VertexBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE VertexBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL VertexBasis_Tetrahedron_(xij=xij, refTetrahedron=refTetrahedron, &
                              ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE VertexBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VertexBasis_Tetrahedron_
REAL(DFP), ALLOCATABLE :: lambda(:, :)

nrow = SIZE(xij, 2)
ALLOCATE (lambda(4, nrow))

CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=nrow, ncol=ncol)

CALL BarycentricVertexBasis_Tetrahedron_(lambda=lambda, ans=ans, &
                                         nrow=nrow, ncol=ncol)

DEALLOCATE (lambda)
END PROCEDURE VertexBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                                  EdgeBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE EdgeBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL EdgeBasis_Tetrahedron_(pe1=pe1, pe2=pe2, pe3=pe3, pe4=pe4, pe5=pe5, &
                            pe6=pe6, xij=xij, refTetrahedron=refTetrahedron, &
                            ans=ans, nrow=nrow, &
                            ncol=ncol)
END PROCEDURE EdgeBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE EdgeBasis_Tetrahedron_
REAL(DFP), ALLOCATABLE :: lambda(:, :)

nrow = SIZE(xij, 2)
ALLOCATE (lambda(4, nrow))

CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=nrow, ncol=ncol)

CALL BarycentricEdgeBasis_Tetrahedron_(lambda=lambda, pe1=pe1, pe2=pe2, &
                                       pe3=pe3, pe4=pe4, pe5=pe5, pe6=pe6, &
                                       ans=ans, nrow=nrow, ncol=ncol)

DEALLOCATE (lambda)
END PROCEDURE EdgeBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                                  FacetBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FacetBasis_Tetrahedron_(ps1=ps1, ps2=ps2, ps3=ps3, ps4=ps4, xij=xij, &
                             refTetrahedron=refTetrahedron, ans=ans, &
                             nrow=nrow, ncol=ncol)
END PROCEDURE FacetBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetBasis_Tetrahedron_
REAL(DFP), ALLOCATABLE :: lambda(:, :)

nrow = SIZE(xij, 2)
ALLOCATE (lambda(4, nrow))

CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=nrow, ncol=ncol)

CALL BarycentricFacetBasis_Tetrahedron_(lambda=lambda, ps1=ps1, ps2=ps2, &
                                        ps3=ps3, ps4=ps4, ans=ans, &
                                        nrow=nrow, ncol=ncol)

DEALLOCATE (lambda)
END PROCEDURE FacetBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                                  CellBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE CellBasis_Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL CellBasis_Tetrahedron_(pb=pb, xij=xij, refTetrahedron=refTetrahedron, &
                            ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE CellBasis_Tetrahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE CellBasis_Tetrahedron_
REAL(DFP), ALLOCATABLE :: lambda(:, :)

nrow = SIZE(xij, 2)
ALLOCATE (lambda(4, nrow))

CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=nrow, ncol=ncol)

CALL BarycentricCellBasis_Tetrahedron_(lambda=lambda, pb=pb, ans=ans, &
                                       nrow=nrow, ncol=ncol)

DEALLOCATE (lambda)
END PROCEDURE CellBasis_Tetrahedron_

!----------------------------------------------------------------------------
!                                             HeirarchicalBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasis_Tetrahedron1
INTEGER(I4B) :: nrow, ncol
CALL HeirarchicalBasis_Tetrahedron1_(order, pe1, pe2, pe3, pe4, pe5, pe6, &
                                     ps1, ps2, ps3, ps4, xij, &
                                     refTetrahedron, ans, &
                                     nrow, ncol, &
                                     faceOrient, edgeOrient)
END PROCEDURE HeirarchicalBasis_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasis_Tetrahedron1_
REAL(DFP), ALLOCATABLE :: lambda(:, :)

nrow = SIZE(xij, 2)

ALLOCATE (lambda(4, nrow))

CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=nrow, ncol=ncol)

! ans(1:nrow, 1:ncol) = BarycentricHeirarchicalBasis_Tetrahedron( &
CALL BarycentricHeirarchicalBasis_Tetrahedron_(lambda=lambda, order=order, &
                                               pe1=pe1, pe2=pe2, pe3=pe3, &
                                               pe4=pe4, pe5=pe5, pe6=pe6, &
                                               ps1=ps1, ps2= &
                                               ps2, ps3=ps3, ps4=ps4, &
                                               ans=ans, nrow=nrow, &
                                               ncol=ncol, &
                                               faceOrient=faceOrient, &
                                               edgeOrient=edgeOrient)

DEALLOCATE (lambda)
END PROCEDURE HeirarchicalBasis_Tetrahedron1_

!----------------------------------------------------------------------------
!                                             HeirarchicalBasis_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasis_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL HeirarchicalBasis_Tetrahedron2_(order, xij, refTetrahedron, ans, nrow, &
                                     ncol)
END PROCEDURE HeirarchicalBasis_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasis_Tetrahedron2_
REAL(DFP), ALLOCATABLE :: lambda(:, :)

nrow = SIZE(xij, 2)
ALLOCATE (lambda(4, nrow))
CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=nrow, ncol=ncol)

CALL BarycentricHeirarchicalBasis_Tetrahedron_(lambda=lambda, order=order, &
                                               ans=ans, nrow=nrow, ncol=ncol)

DEALLOCATE (lambda)
END PROCEDURE HeirarchicalBasis_Tetrahedron2_

!----------------------------------------------------------------------------
!                                               LagrangeEvallAll_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Tetrahedron1
INTEGER(I4B) :: tsize
CALL LagrangeEvalAll_Tetrahedron1_(order=order, x=x, xij=xij, ans=ans, &
                                   tsize=tsize, &
                                   refTetrahedron=refTetrahedron, &
                                   coeff=coeff, &
                                   firstCall=firstCall, basisType=basisType, &
                                   alpha=alpha, &
                                   beta=beta, lambda=lambda)

END PROCEDURE LagrangeEvalAll_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Tetrahedron1_
LOGICAL(LGT) :: firstCall0
INTEGER(I4B) :: ii, basisType0, nrow, ncol
INTEGER(I4B) :: degree(SIZE(xij, 2), 3)
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), xx(1, SIZE(xij, 2)), &
             x31(3, 1)
CHARACTER(:), ALLOCATABLE :: ref0

tsize = SIZE(xij, 2)

basisType0 = INPUT(default=Monomial, option=basisType)
firstCall0 = INPUT(default=.TRUE., option=firstCall)

ref0 = INPUT(default="UNIT", option=refTetrahedron)

IF (PRESENT(coeff)) THEN

  IF (firstCall0) THEN
    CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, &
                                    basisType=basisType0, alpha=alpha, &
                                    beta=beta, lambda=lambda, &
                                    refTetrahedron=ref0, ans=coeff, &
                                    nrow=nrow, ncol=ncol)
  END IF

  coeff0(1:tsize, 1:tsize) = coeff(1:tsize, 1:tsize)

ELSE
  ! coeff0 = TRANSPOSE( &
  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, &
                                  basisType=basisType0, alpha=alpha, &
                                  beta=beta, lambda=lambda, &
                                  refTetrahedron=ref0, ans=coeff0, &
                                  nrow=nrow, ncol=ncol)
END IF

SELECT CASE (basisType0)

CASE (Monomial)

  ! degree = LagrangeDegree_Tetrahedron(order=order)
  CALL LagrangeDegree_Tetrahedron_(order=order, ans=degree, nrow=nrow, &
                                   ncol=ncol)

#ifdef DEBUG_VER

  IF (tsize .NE. SIZE(degree, 1)) THEN
    CALL Errormsg(msg="tdof is not same as size(degree,1)", &
                  routine="LagrangeEvalAll_Tetrahedron1", &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    RETURN
  END IF

#endif

  DO ii = 1, tsize
    xx(1, ii) = x(1)**degree(ii, 1) * x(2)**degree(ii, 2) * &
                x(3)**degree(ii, 3)
  END DO

CASE (Heirarchical)

  ! FIXME:
  x31(1:3, 1) = x(1:3)
  ! xx = HeirarchicalBasis_Tetrahedron(order=order, xij=x31, refTetrahedron=ref0)
  CALL HeirarchicalBasis_Tetrahedron_(order=order, xij=x31, &
                                      refTetrahedron=ref0, &
                                      ans=xx, nrow=nrow, ncol=ncol)

CASE DEFAULT

  !FIXME:
  x31(1:3, 1) = x(1:3)
  CALL OrthogonalBasis_Tetrahedron_(order=order, xij=x31, &
                                    refTetrahedron=ref0, &
                                    ans=xx, nrow=nrow, ncol=ncol)

END SELECT

DO CONCURRENT(ii=1:tsize)
  ans(ii) = DOT_PRODUCT(coeff0(:, ii), xx(1, :))
END DO

END PROCEDURE LagrangeEvalAll_Tetrahedron1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
CALL LagrangeEvalAll_Tetrahedron2_(order=order, x=x, xij=xij, ans=ans, &
                                   nrow=nrow, ncol=ncol, &
                                   refTetrahedron=refTetrahedron, &
                                   coeff=coeff, &
                                   firstCall=firstCall, basisType=basisType, &
                                   alpha=alpha, beta=beta, &
                                   lambda=lambda)
END PROCEDURE LagrangeEvalAll_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Tetrahedron2_
LOGICAL(LGT) :: firstCall0

INTEGER(I4B) :: ii, jj, basisType0, indx(7), degree(SIZE(xij, 2), 3)

REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), &
             xx(SIZE(x, 2), SIZE(xij, 2)), areal

CHARACTER(:), ALLOCATABLE :: ref0

nrow = SIZE(x, 2)
ncol = SIZE(xij, 2)

basisType0 = INPUT(default=Monomial, option=basisType)
firstCall0 = INPUT(default=.TRUE., option=firstCall)
ref0 = INPUT(default="UNIT", option=refTetrahedron)

IF (PRESENT(coeff)) THEN

  IF (firstCall0) THEN

    ! coeff = LagrangeCoeff_Tetrahedron(&
    CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, &
                                    basisType=basisType0, alpha=alpha, &
                                    beta=beta, lambda=lambda, &
                                    refTetrahedron=ref0, ans=coeff, &
                                    nrow=indx(1), ncol=indx(2))

  END IF

  coeff0(1:ncol, 1:ncol) = coeff(1:ncol, 1:ncol)

ELSE

  ! coeff0 = LagrangeCoeff_Tetrahedron(&
  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, &
                                  basisType=basisType0, alpha=alpha, &
                                  beta=beta, lambda=lambda, &
                                  refTetrahedron=ref0, ans=coeff0, &
                                  nrow=indx(1), ncol=indx(2))
END IF

SELECT CASE (basisType0)

CASE (Monomial)

  ! degree = LagrangeDegree_Tetrahedron(order=order)
  CALL LagrangeDegree_Tetrahedron_(order=order, ans=degree, nrow=indx(1), &
                                   ncol=indx(2))

#ifdef DEBUG_VER
  IF (ncol .NE. SIZE(degree, 1)) THEN
    CALL Errormsg(msg="tdof is not same as size(degree,1)", &
                  routine="LagrangeEvalAll_Tetrahedron1", &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    RETURN
  END IF
#endif

  DO ii = 1, ncol
    indx(1:3) = degree(ii, 1:3)

    DO jj = 1, nrow
      areal = x(1, jj)**indx(1) * x(2, jj)**indx(2) * x(3, jj)**indx(3)
      xx(jj, ii) = areal
    END DO

  END DO

CASE (Heirarchical)

  CALL HeirarchicalBasis_Tetrahedron_(order=order, xij=x, &
                                      refTetrahedron=ref0, ans=xx, &
                                      nrow=indx(1), ncol=indx(2))

CASE DEFAULT

  CALL OrthogonalBasis_Tetrahedron_(order=order, xij=x, refTetrahedron=ref0, &
                                    ans=xx, nrow=indx(1), ncol=indx(2))

END SELECT

! ans = MATMUL(xx, coeff0)

CALL GEMM(C=ans(1:nrow, 1:ncol), alpha=1.0_DFP, A=xx, B=coeff0)

END PROCEDURE LagrangeEvalAll_Tetrahedron2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadratureNumber_Tetrahedron
INTEGER(I4B) :: n

ans = QuadratureNumberTetrahedronSolin(order=order)

IF (ans .LT. 0) THEN
  n = 1_I4B + INT(order / 2, kind=I4B)
  ans = n * (n + 1) * n
END IF

END PROCEDURE QuadratureNumber_Tetrahedron

!----------------------------------------------------------------------------
!                                               QuadraturePoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Tetrahedron1
INTEGER(I4B) :: nrow, ncol, n

nrow = 4
ncol = QuadratureNumber_Tetrahedron(order=order, quadType=quadType)

ALLOCATE (ans(nrow, ncol))

CALL QuadraturePoint_Tetrahedron1_(order, quadType, refTetrahedron, xij, &
                                   ans, nrow, ncol)

END PROCEDURE QuadraturePoint_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Tetrahedron1_
INTEGER(I4B), PARAMETER :: nsd = 3
CHARACTER(1) :: astr
INTEGER(I4B) :: ii, jj
REAL(DFP) :: areal
REAL(DFP), ALLOCATABLE :: xin(:, :)
LOGICAL(LGT) :: abool

abool = order .GT. MAX_ORDER_TETRAHEDRON_SOLIN
IF (abool) THEN
  CALL TensorQuadraturepoint_Tetrahedron_(order=order, quadtype=quadtype, &
                                          refTetrahedron=refTetrahedron, &
                                          xij=xij, ans=ans, &
                                          nrow=nrow, ncol=ncol)
  RETURN
END IF

CALL QuadraturePointTetrahedronSolin(order=order, ans=ans, nrow=nrow, &
                                     ncol=ncol)

! CALL Reallocate(ans, 4_I4B, SIZE(temp_t, 2, kind=I4B))

! xin is a copy of the points, so that it does not alias ans below

IF (PRESENT(xij)) THEN
  ! ans(1:3, :) = FromUnitTetrahedron2Tetrahedron(  &
  xin = ans(1:nsd, 1:ncol)
  CALL FromUnitTetrahedron2Tetrahedron_(xin=xin, &
                                        x1=xij(:, 1), x2=xij(:, 2), &
                                        x3=xij(:, 3), x4=xij(:, &
                                        4), ans=ans, &
                                        nrow=ii, ncol=jj)

  areal = JacobianTetrahedron(from="UNIT", to="TETRAHEDRON", xij=xij)

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

  RETURN

END IF

astr = UpperCase(reftetrahedron(1:1))

IF (astr .EQ. "B") THEN

  xin = ans(1:nsd, 1:ncol)
  CALL FromUnitTetrahedron2BiUnitTetrahedron_(xin=xin, ans=ans, nrow=ii, &
                                              ncol=jj)

  areal = JacobianTetrahedron(from="UNIT", to="BIUNIT")

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

END IF

END PROCEDURE QuadraturePoint_Tetrahedron1_

!----------------------------------------------------------------------------
!                                              QuadraturePoint_Tetrahedron2
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Tetrahedron2
INTEGER(I4B) :: nrow, ncol
nrow = 4
ncol = nips(1)
ALLOCATE (ans(nrow, ncol))
CALL QuadraturePoint_Tetrahedron2_(nips=nips, quadType=quadType, &
                                   refTetrahedron=refTetrahedron, xij=xij, &
                                   ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Tetrahedron2_
INTEGER(I4B) :: order

order = QuadratureOrderTetrahedronSolin(nips(1))

IF (order .LT. 0) THEN

  CALL Errormsg( &
    msg = "This routine is available for nips = [&
    &  1, 4, 5, 11, 14, 24, 31, 43, 53, 126, 210, 330, 495, 715, 1001] &
    & TRY CALLING TensorQuadraturePoint_Tetrahedron() instead.", &
     routine = "QuadraturePoint_Tetrahedron2()", &
     file = __FILE__, line = __LINE__, unitno = stderr)

  nrow = 0; ncol = 0
  RETURN

END IF

CALL Quadraturepoint_Tetrahedron1_(order=order, quadtype=quadType, &
                                   refTetrahedron=refTetrahedron, xij=xij, &
                                   ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Tetrahedron2_

!----------------------------------------------------------------------------
!                                         TensorQuadraturePoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Tetrahedron1
INTEGER(I4B) :: n(3), nrow, ncol

n = 1_I4B + INT(order / 2, kind=I4B)
n(2) = n(2) + 1

nrow = 4
ncol = n(1) * n(2) * n(3)

ALLOCATE (ans(nrow, ncol))

CALL TensorQuadraturePoint_Tetrahedron2_(nipsx=n(1), nipsy=n(2), &
                                         nipsz=n(3), quadType=quadType, &
                                         reftetrahedron=reftetrahedron, &
                                         xij=xij, &
                                         ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE TensorQuadraturePoint_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Tetrahedron1_
INTEGER(I4B) :: n(3)

n = 1_I4B + INT(order / 2, kind=I4B)
n(2) = n(2) + 1

CALL TensorQuadraturePoint_Tetrahedron2_(nipsx=n(1), nipsy=n(2), &
                                         nipsz=n(3), quadType=quadType, &
                                         refTetrahedron=refTetrahedron, &
                                         xij=xij, &
                                         ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE TensorQuadraturePoint_Tetrahedron1_

!----------------------------------------------------------------------------
!                                         TensorQuadraturePoint_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Tetrahedron2
INTEGER(I4B) :: nrow, ncol

nrow = 4
ncol = nipsx(1) * nipsy(1) * nipsz(1)

ALLOCATE (ans(nrow, ncol))

CALL TensorQuadraturePoint_Tetrahedron2_(nipsx=nipsx, nipsy=nipsy, &
                                         nipsz=nipsz, quadType=quadType, &
                                         refTetrahedron=refTetrahedron, &
                                         xij=xij, &
                                         ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE TensorQuadraturePoint_Tetrahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Tetrahedron2_
INTEGER(I4B), PARAMETER :: nsd = 3
REAL(DFP), PARAMETER :: one_by_64 = 1.0_DFP / 64.0_DFP

REAL(DFP) :: areal
REAL(DFP), ALLOCATABLE :: xin(:, :)

INTEGER(I4B) :: ii, jj
CHARACTER(1) :: astr

nrow = 4
ncol = nipsx(1) * nipsy(1) * nipsz(1)

! The jacobian of the map from the biunit hexahedron (a, b, c) to the unit
! tetrahedron is (1 - b) * (1 - c)**2 / 64. The Jacobi rules in b and c
! include the factors (1 - b) and (1 - c)**2. With n points, the Gauss
! rules in a and c are exact to degree 2n - 1, the Radau rule in b is exact
! to degree 2n - 2.

! temp_q = QuadraturePoint_Hexahedron(&
CALL QuadraturePoint_Hexahedron_(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                                 quadType1=GaussLegendre, &
                                 quadType2=GaussJacobiRadauLeft, &
                                 quadType3=GaussJacobi, &
                                 refHexahedron="BIUNIT", alpha2=1.0_DFP, &
                                 beta2=0.0_DFP, alpha3=2.0_DFP, &
                                 beta3=0.0_DFP, ans=ans, nrow=ii, ncol=jj)

! xin is a copy of the points, so that it does not alias ans

! ans(1:nsd, :) = FromBiUnitHexahedron2UnitTetrahedron(xin=temp_q(1:3, :))
xin = ans(1:nsd, 1:ncol)
CALL FromBiUnitHexahedron2UnitTetrahedron_(xin=xin, ans=ans, nrow=ii, &
                                           ncol=jj)

DO CONCURRENT(ii=1:ncol)
  ans(nrow, ii) = ans(nrow, ii) * one_by_64
END DO

IF (PRESENT(xij)) THEN

  ! ans(1:3, :) = FromUnitTetrahedron2Tetrahedron(  &
  xin = ans(1:nsd, 1:ncol)
  CALL FromUnitTetrahedron2Tetrahedron_(xin=xin, &
                                        x1=xij(:, 1), x2=xij(:, 2), &
                                        x3=xij(:, 3), x4=xij(:, &
                                        4), ans=ans, &
                                        nrow=ii, ncol=jj)

  areal = JacobianTetrahedron(from="UNIT", to="TETRAHEDRON", xij=xij)

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

  RETURN
END IF

astr = UpperCase(reftetrahedron(1:1))

IF (astr .EQ. "B") THEN
  xin = ans(1:nsd, 1:ncol)
  CALL FromUnitTetrahedron2BiUnitTetrahedron_(xin=xin, ans=ans, nrow=ii, &
                                              ncol=jj)

  areal = JacobianTetrahedron(from="UNIT", to="BIUNIT")

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO
  RETURN
END IF

END PROCEDURE TensorQuadraturePoint_Tetrahedron2_

!----------------------------------------------------------------------------
!                                       LagrangeGradientEvalAll_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Tetrahedron1
INTEGER(I4B) :: dim1, dim2, dim3
CALL LagrangeGradientEvalAll_Tetrahedron1_(order=order, x=x, xij=xij, &
                                           ans=ans, dim1=dim1, dim2=dim2, &
                                           dim3=dim3, &
                                           refTetrahedron=refTetrahedron, &
                                           coeff=coeff, firstCall=firstCall, &
                                           basisType=basisType, &
                                           alpha=alpha, &
                                           beta=beta, lambda=lambda)
END PROCEDURE LagrangeGradientEvalAll_Tetrahedron1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Tetrahedron1_
LOGICAL(LGT) :: firstCall0
INTEGER(I4B) :: ii, basisType0, ai, bi, ci, degree(SIZE(xij, 2), 3), &
                indx(3), jj
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), &
             xx(SIZE(x, 2), SIZE(xij, 2), 3), ar, br, cr, areal, breal, creal
CHARACTER(:), ALLOCATABLE :: ref0

dim1 = SIZE(x, 2)
dim2 = SIZE(xij, 2)
dim3 = 3

basisType0 = INPUT(default=Monomial, option=basisType)
firstCall0 = INPUT(default=.TRUE., option=firstCall)
ref0 = INPUT(default="UNIT", option=refTetrahedron)

IF (PRESENT(coeff)) THEN
  IF (firstCall0) THEN
    ! coeff = LagrangeCoeff_Tetrahedron(order=order, xij=xij, &
    CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, &
                                    basisType=basisType0, alpha=alpha, &
                                    beta=beta, lambda=lambda, &
                                    refTetrahedron=ref0, ans=coeff, &
                                    nrow=indx(1), ncol=indx(2))

  END IF

  coeff0(1:dim2, 1:dim2) = coeff(1:dim2, 1:dim2)

ELSE

  CALL LagrangeCoeff_Tetrahedron_(order=order, xij=xij, ans=coeff0, &
                                  nrow=indx(1), ncol=indx(2), &
                                  basisType=basisType0, alpha=alpha, &
                                  beta=beta, lambda=lambda, &
                                  refTetrahedron=ref0)
END IF

SELECT CASE (basisType0)

CASE (Monomial)

  CALL LagrangeDegree_Tetrahedron_(order=order, ans=degree, nrow=indx(1), &
                                   ncol=indx(2))

#ifdef DEBUG_VER
  IF (dim2 .NE. SIZE(degree, 1)) THEN
    CALL Errormsg(msg="tdof is not same as size(degree,1)", &
                  routine="LagrangeEvalAll_Tetrahedron1", &
                  file=__FILE__, line=__LINE__, unitno=stderr)
    RETURN
  END IF

#endif

  DO ii = 1, dim2
    ai = MAX(degree(ii, 1_I4B) - 1_I4B, 0_I4B)
    bi = MAX(degree(ii, 2_I4B) - 1_I4B, 0_I4B)
    ci = MAX(degree(ii, 3_I4B) - 1_I4B, 0_I4B)

    ar = REAL(degree(ii, 1_I4B), DFP)
    br = REAL(degree(ii, 2_I4B), DFP)
    cr = REAL(degree(ii, 3_I4B), DFP)

    indx(1:3) = degree(ii, 1:3)

    DO jj = 1, dim1
      areal = (ar * x(1, jj)**ai) * x(2, jj)**indx(2) * x(3, jj)**indx(3)
      breal = x(1, jj)**indx(1) * (br * x(2, jj)**bi) * x(3, jj)**indx(3)
      creal = x(1, jj)**indx(1) * x(2, jj)**indx(2) * (cr * x(3, jj)**ci)

      xx(jj, ii, 1) = areal
      xx(jj, ii, 2) = breal
      xx(jj, ii, 3) = creal
    END DO

  END DO

CASE (Heirarchical)

  xx = HeirarchicalBasisGradient_Tetrahedron(order=order, xij=x, &
                                             refTetrahedron=ref0)

CASE DEFAULT
  xx = OrthogonalBasisGradient_Tetrahedron(order=order, xij=x, &
                                           refTetrahedron=ref0)

END SELECT

DO ii = 1, 3
  ! ans(:, ii, :) = TRANSPOSE(MATMUL(xx(:, :, ii), coeff0))
  ans(1:dim1, 1:dim2, ii) = MATMUL(xx(:, :, ii), coeff0)
END DO

ref0 = ""

END PROCEDURE LagrangeGradientEvalAll_Tetrahedron1_

!----------------------------------------------------------------------------
!                                       OrthogonalBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasisGradient_Tetrahedron1
INTEGER(I4B) :: dim1, dim2, dim3
CALL OrthogonalBasisGradient_Tetrahedron1_( &
  order=order, xij=xij, refTetrahedron=refTetrahedron, ans=ans, dim1=dim1, &
  dim2=dim2, dim3=dim3)
END PROCEDURE OrthogonalBasisGradient_Tetrahedron1

!----------------------------------------------------------------------------
!                                       OrthogonalBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasisGradient_Tetrahedron1_
CHARACTER(1) :: layout
REAL(DFP) :: x(1:3, 1:SIZE(xij, 2))
REAL(DFP) :: P1(SIZE(xij, 2), 0:order)
REAL(DFP) :: Q1(SIZE(xij, 2), 0:order)
REAL(DFP) :: R1(SIZE(xij, 2), 0:order)
REAL(DFP) :: dP1(SIZE(xij, 2), 0:order)
REAL(DFP) :: dQ1(SIZE(xij, 2), 0:order)
REAL(DFP) :: dR1(SIZE(xij, 2), 0:order)
REAL(DFP), DIMENSION(SIZE(xij, 2)) :: hb, hc, hbp, hbp1, hcq, hcq1, &
                                      a2, b2, ga, gb, gc
REAL(DFP) :: areal, breal, scale
INTEGER(I4B) :: cnt
INTEGER(I4B) :: p, q, r
LOGICAL(LGT) :: isBiunit

dim1 = SIZE(xij, 2)
dim2 = (order + 1) * (order + 2) * (order + 3) / 6
dim3 = 3

layout = UpperCase(refTetrahedron(1:1))
isBiunit = layout .EQ. "B"

! scale is the derivative of the biunit coordinates
IF (isBiunit) THEN
  x = FromBiUnitTetrahedron2BiUnitHexahedron(xin=xij)
  scale = 1.0_DFP
ELSE
  x = FromUnitTetrahedron2BiUnitHexahedron(xin=xij)
  scale = 2.0_DFP
END IF

! Let (a, b, c) be the collapsed coordinates of the biunit point (x, y, z),
! hb = (1 - b) / 2 and hc = (1 - c) / 2. Then y + z = -2 * hb * hc, and
!
! da/dx = 1 / (hb * hc)
! da/dy = da/dz = (1 + a) / (2 * hb * hc)
! db/dy = 1 / hc
! db/dz = (1 + b) / (2 * hc)
! dc/dz = 1
!
! The factors 1 / hb and 1 / hc cancel with the powers of hb and hc in the
! basis. So ga holds (d/da) / (hb * hc) and gb holds (d/db) / hc, which are
! finite also at the points where hb or hc is zero.

hb = 0.5_DFP * (1.0_DFP - x(2, :))
hc = 0.5_DFP * (1.0_DFP - x(3, :))
a2 = 0.5_DFP * (1.0_DFP + x(1, :))
b2 = 0.5_DFP * (1.0_DFP + x(2, :))

P1 = LegendreEvalAll(n=order, x=x(1, :))
dP1 = LegendreGradientEvalAll(n=order, x=x(1, :))
cnt = 0

DO p = 0, order
  areal = -0.5_DFP * REAL(p, DFP)

  Q1 = JacobiEvalAll( &
    & n = order, &
    & x = x(2, :), &
    & alpha = REAL(2 * p + 1, DFP), &
    & beta = 0.0_DFP  &
    & )

  dQ1 = JacobiGradientEvalAll( &
    & n = order, &
    & x = x(2, :), &
    & alpha = REAL(2 * p + 1, DFP), &
    & beta = 0.0_DFP  &
    & )

  hbp = hb**p
  hbp1 = hb**MAX(p - 1_I4B, 0_I4B)

  DO q = 0, order - p

    breal = -0.5_DFP * REAL(p + q, DFP)

    R1 = JacobiEvalAll( &
      & n = order, &
      & x = x(3, :), &
      & alpha = REAL(2 * p + 2 * q + 2, DFP), &
      & beta = 0.0_DFP  &
      & )

    dR1 = JacobiGradientEvalAll( &
      & n = order, &
      & x = x(3, :), &
      & alpha = REAL(2 * p + 2 * q + 2, DFP), &
      & beta = 0.0_DFP  &
      & )

    hcq = hc**(p + q)
    hcq1 = hc**MAX(p + q - 1_I4B, 0_I4B)

    DO r = 0, order - p - q
      cnt = cnt + 1

      ga = dP1(:, p) * Q1(:, q) * R1(:, r) * hbp1 * hcq1

      gb = P1(:, p) * R1(:, r) * hcq1 &
           *(areal * hbp1 * Q1(:, q) + hbp * dQ1(:, q))

      gc = P1(:, p) * Q1(:, q) * hbp &
           *(breal * hcq1 * R1(:, r) + hcq * dR1(:, r))

      ans(1:dim1, cnt, 1) = scale * ga
      ans(1:dim1, cnt, 2) = scale * (a2 * ga + gb)
      ans(1:dim1, cnt, 3) = scale * (a2 * ga + b2 * gb + gc)
    END DO
  END DO
END DO

END PROCEDURE OrthogonalBasisGradient_Tetrahedron1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasisGradient_Tetrahedron1
INTEGER(I4B) :: dim1, dim2, dim3
CALL HeirarchicalBasisGradient_Tetrahedron1_(order=order, pe1=pe1, pe2=pe2, &
                                             pe3=pe3, pe4=pe4, pe5=pe5, &
                                             pe6=pe6, ps1=ps1, ps2=ps2, &
                                             ps3=ps3, ps4=ps4, &
                                             xij=xij, &
                                             refTetrahedron=refTetrahedron, &
                                             ans=ans, dim1=dim1, &
                                             dim2=dim2, &
                                             dim3=dim3, &
                                             faceOrient=faceOrient, &
                                             edgeOrient=edgeOrient)
END PROCEDURE HeirarchicalBasisGradient_Tetrahedron1

!----------------------------------------------------------------------------
!                                     HeirarchicalBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasisGradient_Tetrahedron1_
CHARACTER(1) :: name
REAL(DFP), ALLOCATABLE :: ans0(:, :, :), lambda(:, :)
INTEGER(I4B) :: indx(2)

dim1 = SIZE(xij, 2)

dim2 = 4 + pe1 + pe2 + pe3 + pe4 + pe5 + pe6 - 6 &
       + (ps1 - 1) * (ps1 - 2) / 2 &
       + (ps2 - 1) * (ps2 - 2) / 2 &
       + (ps3 - 1) * (ps3 - 2) / 2 &
       + (ps4 - 1) * (ps4 - 2) / 2 &
       + (order - 1) * (order - 2) * (order - 3) / 6_I4B

dim3 = 3

ALLOCATE (ans0(dim1, dim2, dim3 + 1), lambda(4, dim1))

CALL BarycentricCoordTetrahedron_(xin=xij, refTetrahedron=refTetrahedron, &
                                  ans=lambda, nrow=indx(1), ncol=indx(2))

ans0 = BarycentricHeirarchicalBasisGradient_Tetrahedron(lambda=lambda, &
                                                        order=order, &
                                                        pe1=pe1, pe2=pe2, &
                                                        pe3=pe3, pe4=pe4, &
                                                        pe5=pe5, pe6=pe6, &
                                                        ps1=ps1, ps2=ps2, &
                                                        ps3=ps3, ps4=ps4, &
                                                        faceOrient=faceOrient, edgeOrient=edgeOrient)

ans(1:dim1, 1:dim2, 1) = ans0(:, :, 2) - ans0(:, :, 1)
ans(1:dim1, 1:dim2, 2) = ans0(:, :, 3) - ans0(:, :, 1)
ans(1:dim1, 1:dim2, 3) = ans0(:, :, 4) - ans0(:, :, 1)

name = UpperCase(refTetrahedron(1:1))
IF (name .EQ. "B") THEN
  ans(1:dim1, 1:dim2, 1:dim3) = 0.5_DFP * ans(1:dim1, 1:dim2, 1:dim3)
END IF

DEALLOCATE (ans0, lambda)
END PROCEDURE HeirarchicalBasisGradient_Tetrahedron1_

!----------------------------------------------------------------------------
!                                     HeirarchicalBasisGradient_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasisGradient_Tetrahedron2
INTEGER(I4B) :: dim1, dim2, dim3
CALL HeirarchicalBasisGradient_Tetrahedron2_(order=order, xij=xij, &
                                             refTetrahedron=refTetrahedron, &
                                             ans=ans, dim1=dim1, &
                                             dim2=dim2, dim3=dim3)
END PROCEDURE HeirarchicalBasisGradient_Tetrahedron2

!----------------------------------------------------------------------------
!                                    HeirarchicalBasisGradient_Tetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE HeirarchicalBasisGradient_Tetrahedron2_
CALL HeirarchicalBasisGradient_Tetrahedron1_(order=order, pe1=order, &
                                             pe2=order, pe3=order, &
                                             pe4=order, pe5=order, &
                                             pe6=order, ps1=order, &
                                             ps2=order, ps3=order, &
                                             ps4=order, xij=xij, &
                                             refTetrahedron=refTetrahedron, &
                                             ans=ans, dim1=dim1, &
                                             dim2=dim2, &
                                             dim3=dim3)
END PROCEDURE HeirarchicalBasisGradient_Tetrahedron2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
!                                                 OrientedFacet_Tetrahedron
!----------------------------------------------------------------------------

! Returns the vertices of facet `fid` in global order.
!
! `facet` holds the local vertices of the facet in mesh order.
! `faceOrient(1, fid)` is the rotation r (0, 1 or 2) and
! `faceOrient(2, fid)` is the reflection (1 or -1), as set by
! ReferenceTriangle_Method:FaceShapeMetaData_Triangle.
! Position r+1 of `facet` holds the smallest global vertex. With
! reflection 1 the next two positions follow it cyclically, with -1
! they follow it in reverse. Without `faceOrient` the code is (0, 1).

PURE SUBROUTINE OrientedFacet_Tetrahedron(facet, fid, faceOrient, abc)
  INTEGER(I4B), INTENT(IN) :: facet(3)
  INTEGER(I4B), INTENT(IN) :: fid
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
  INTEGER(I4B), INTENT(OUT) :: abc(3)

  INTEGER(I4B) :: r, p1, p2, p3

  r = 0
  p2 = 1
  IF (PRESENT(faceOrient)) THEN
    r = MODULO(faceOrient(1, fid), 3_I4B)
    p2 = faceOrient(2, fid)
  END IF

  p1 = r + 1
  IF (p2 .GE. 0_I4B) THEN
    p2 = MODULO(r + 1_I4B, 3_I4B) + 1
    p3 = MODULO(r + 2_I4B, 3_I4B) + 1
  ELSE
    p2 = MODULO(r + 2_I4B, 3_I4B) + 1
    p3 = MODULO(r + 1_I4B, 3_I4B) + 1
  END IF

  abc(1) = facet(p1)
  abc(2) = facet(p2)
  abc(3) = facet(p3)
END SUBROUTINE OrientedFacet_Tetrahedron

!----------------------------------------------------------------------------
!                                                    KernelRows_Tetrahedron
!----------------------------------------------------------------------------

! Rows `i1:i2` of the Lobatto kernel table `phi` that hold
! lambda(max) - lambda(min) of the vertex pair (v1, v2). The six pairs
! are stored in the order (1,2), (1,3), (1,4), (2,3), (2,4), (3,4), each
! with `nrow` rows. `sgn` is 1 if v2 > v1, so the rows hold
! lambda(v2) - lambda(v1), and -1 otherwise.

PURE SUBROUTINE KernelRows_Tetrahedron(v1, v2, nrow, i1, i2, sgn)
  INTEGER(I4B), INTENT(IN) :: v1, v2, nrow
  INTEGER(I4B), INTENT(OUT) :: i1, i2
  REAL(DFP), INTENT(OUT) :: sgn

  INTEGER(I4B), PARAMETER :: pairId(4, 4) = RESHAPE([ &
                                                    0, 1, 2, 3, &
                                                    1, 0, 4, 5, &
                                                    2, 4, 0, 6, &
                                                    3, 5, 6, 0], [4, 4])

  i1 = (pairId(v1, v2) - 1) * nrow + 1
  i2 = i1 + nrow - 1
  sgn = MERGE(1.0_DFP, -1.0_DFP, v2 .GT. v1)
END SUBROUTINE KernelRows_Tetrahedron

END SUBMODULE Methods

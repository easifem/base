! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This programris free software: you can redistribute it and/or modify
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

SUBMODULE(PyramidInterpolationUtility) Methods
USE BaseMethod
USE JacobiPolynomialUtility, ONLY: JacobiEvalAll_
USE JacobiPolynomialUtility, ONLY: JacobiGaussQuadrature
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalAll_
USE LegendrePolynomialUtility, ONLY: LegendreEvalAll_
USE LegendrePolynomialUtility, ONLY: LegendreGradientEvalAll_
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle_
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                     EdgeConnectivity_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE EdgeConnectivity_Pyramid
ans(:, 1) = [1, 2]
ans(:, 2) = [1, 4]
ans(:, 3) = [1, 5]
ans(:, 4) = [2, 3]
ans(:, 5) = [2, 5]
ans(:, 6) = [3, 4]
ans(:, 7) = [3, 5]
ans(:, 8) = [4, 5]
END PROCEDURE EdgeConnectivity_Pyramid

!----------------------------------------------------------------------------
!                                                 FacetConnectivity_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetConnectivity_Pyramid
ans(:, 1) = [4, Quadrangle4, 1, 4, 3, 2]
ans(:, 2) = [3, Triangle3, 2, 3, 5, 0]
ans(:, 3) = [3, Triangle3, 3, 4, 5, 0]
ans(:, 4) = [3, Triangle3, 1, 5, 4, 0]
ans(:, 5) = [3, Triangle3, 1, 2, 5, 0]
END PROCEDURE FacetConnectivity_Pyramid

!----------------------------------------------------------------------------
!                                                     RefElemDomain_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE RefElemDomain_Pyramid
ans = "BIUNIT"
END PROCEDURE RefElemDomain_Pyramid

!----------------------------------------------------------------------------
!                                                LagrangeDegree_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDegree_Pyramid
! The Lagrange functions of a pyramid are not polynomials, so they have no
! monomial degrees.
ALLOCATE (ans(0, 3))
END PROCEDURE LagrangeDegree_Pyramid

!----------------------------------------------------------------------------
!                                                        LagrangeDOF_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDOF_Pyramid
ans = (order + 1) * (order + 2) * (2 * order + 3) / 6
END PROCEDURE LagrangeDOF_Pyramid

!----------------------------------------------------------------------------
!                                                    LagrangeInDOF_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeInDOF_Pyramid
ans = MAX(0_I4B, (order - 1) * (order - 2) * (2 * order - 3) / 6_I4B)
END PROCEDURE LagrangeInDOF_Pyramid

!----------------------------------------------------------------------------
!                                                        GetTotalDOF_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalDOF_Pyramid
ans = (order + 1) * (order + 2) * (2 * order + 3) / 6
END PROCEDURE GetTotalDOF_Pyramid

!----------------------------------------------------------------------------
!                                                    GetTotalInDOF_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalInDOF_Pyramid
ans = LagrangeInDOF_Pyramid(order=order)
END PROCEDURE GetTotalInDOF_Pyramid

!----------------------------------------------------------------------------
!                                                 EquidistancePoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Pyramid
INTEGER(I4B) :: nrow, ncol
nrow = 3
IF (PRESENT(xij)) nrow = SIZE(xij, 1)
ncol = LagrangeDOF_Pyramid(order=order)
ALLOCATE (ans(nrow, ncol))
CALL EquidistancePoint_Pyramid_(order=order, ans=ans, nrow=nrow, ncol=ncol, &
                                xij=xij)
END PROCEDURE EquidistancePoint_Pyramid

!----------------------------------------------------------------------------
!                                                EquidistancePoint_Pyramid_
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Pyramid_
INTEGER(I4B) :: grid(3, (order + 1) * (order + 2) * (2 * order + 3) / 6), ii
REAL(DFP) :: shapeVal(5), refCoord(3, 5)

nrow = 3
IF (PRESENT(xij)) nrow = SIZE(xij, 1)
ncol = LagrangeDOF_Pyramid(order=order)

CALL PyramidGrid(order=order, grid=grid)
refCoord = RefCoord_Pyramid("BIUNIT")

DO ii = 1, ncol
  shapeVal = PyramidGridShape(order=order, node=grid(:, ii))
  IF (PRESENT(xij)) THEN
    ans(1:nrow, ii) = MATMUL(xij(1:nrow, 1:5), shapeVal)
  ELSE
    ans(1:nrow, ii) = MATMUL(refCoord, shapeVal)
  END IF
END DO
END PROCEDURE EquidistancePoint_Pyramid_

!----------------------------------------------------------------------------
!                                               EquidistanceInPoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistanceInPoint_Pyramid
REAL(DFP), ALLOCATABLE :: temp(:, :)
INTEGER(I4B) :: tdof, tin

temp = EquidistancePoint_Pyramid(order=order, xij=xij)
tdof = LagrangeDOF_Pyramid(order=order)
tin = LagrangeInDOF_Pyramid(order=order)
ans = temp(:, tdof - tin + 1:tdof)
END PROCEDURE EquidistanceInPoint_Pyramid

!----------------------------------------------------------------------------
!                                                InterpolationPoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Pyramid
REAL(DFP), ALLOCATABLE :: temp(:, :)
INTEGER(I4B) :: nrow, ncol

nrow = 3
IF (PRESENT(xij)) nrow = SIZE(xij, 1)
ALLOCATE (temp(nrow, LagrangeDOF_Pyramid(order=order)))

CALL InterpolationPoint_Pyramid_(order=order, ipType=ipType, ans=temp, &
                                 nrow=nrow, ncol=ncol, layout=layout, &
                                 xij=xij, alpha=alpha, beta=beta, &
                                 lambda=lambda)

nodecoord = temp(1:nrow, 1:ncol)
END PROCEDURE InterpolationPoint_Pyramid

!----------------------------------------------------------------------------
!                                               InterpolationPoint_Pyramid_
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Pyramid_
INTEGER(I4B) :: lineType
LOGICAL(LGT) :: isok

! Order 0 has one point, the centroid, for each type
IF (order .EQ. 0) THEN
  CALL EquidistancePoint_Pyramid_(order=order, ans=ans, nrow=nrow, &
                                  ncol=ncol, xij=xij)
  RETURN
END IF

! The faces share edges and vertices. This works only if the points of a line
! have both end points and are symmetric.
isok = .TRUE.

SELECT CASE (ipType)
CASE (Equidistance)
  CALL EquidistancePoint_Pyramid_(order=order, ans=ans, nrow=nrow, &
                                  ncol=ncol, xij=xij)
  RETURN

CASE (GaussLegendreLobatto, IsaacLegendre, BlythPozLegendre)
  lineType = GaussLegendreLobatto

CASE (GaussChebyshevLobatto, IsaacChebyshev, BlythPozChebyshev)
  lineType = GaussChebyshevLobatto

CASE (GaussUltrasphericalLobatto)
  lineType = ipType
  isok = PRESENT(lambda)

CASE (GaussJacobiLobatto)
  lineType = ipType
  isok = PRESENT(alpha) .AND. PRESENT(beta)
  IF (isok) isok = ABS(alpha - beta) .LE. EPSILON(1.0_DFP)

CASE DEFAULT
  lineType = ipType
  isok = .FALSE.
END SELECT

IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="ipType has no pyramid points. It must be "// &
                "Equidistance, or a symmetric type with end points, such "// &
                "as GaussLegendreLobatto. ipType="//ToString(ipType), &
                routine="InterpolationPoint_Pyramid_()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  nrow = 0
  ncol = 0
  RETURN
END IF

CALL FaceBasedPoints(order=order, ipType=ipType, lineType=lineType, &
                     ans=ans, nrow=nrow, ncol=ncol, xij=xij, alpha=alpha, &
                     beta=beta, lambda=lambda)
END PROCEDURE InterpolationPoint_Pyramid_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid1
INTEGER(I4B) :: tsize
ans = 0.0_DFP
CALL LagrangeCoeff_Pyramid1_(order=order, i=i, xij=xij, ans=ans, &
                             tsize=tsize)
END PROCEDURE LagrangeCoeff_Pyramid1

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid2
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Pyramid2_(order=order, i=i, v=v, &
                             isVandermonde=.TRUE., ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Pyramid2

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid3
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Pyramid3_(order=order, i=i, v=v, ipiv=ipiv, &
                             ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Pyramid3

!----------------------------------------------------------------------------
!                                                    LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid4
INTEGER(I4B) :: nrow, ncol

ans = 0.0_DFP
CALL LagrangeCoeff_Pyramid4_(order=order, xij=xij, basisType=basisType, &
               refPyramid=refPyramid, alpha=alpha, beta=beta, lambda=lambda, &
                             ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE LagrangeCoeff_Pyramid4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid1_
REAL(DFP) :: v(SIZE(xij, 2), SIZE(xij, 2))
INTEGER(I4B) :: nrow, ncol

CALL OrthogonalBasis_Pyramid_(order=order, xij=xij, refPyramid="BIUNIT", &
                              ans=v, nrow=nrow, ncol=ncol)
CALL LagrangeCoeff_Pyramid2_(order=order, i=i, v=v, &
                             isVandermonde=.TRUE., ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Pyramid1_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid2_
REAL(DFP), DIMENSION(SIZE(v, 1), SIZE(v, 2)) :: vtemp
INTEGER(I4B), DIMENSION(SIZE(v, 1)) :: ipiv
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

vtemp = v; ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP; ipiv = 0_I4B
CALL GetLU(A=vtemp, IPIV=ipiv, info=info)
CALL LUSolve(A=vtemp, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Pyramid2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid3_
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP
CALL LUSolve(A=v, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Pyramid3_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid4_
CHARACTER(:), ALLOCATABLE :: refPyramid0

nrow = 0
ncol = 0
IF (.NOT. IsValidBasis(basisType, "LagrangeCoeff_Pyramid4_()")) RETURN

refPyramid0 = "BIUNIT"
IF (PRESENT(refPyramid)) refPyramid0 = refPyramid

CALL OrthogonalBasis_Pyramid_(order=order, xij=xij, refPyramid=refPyramid0, &
                              ans=ans, nrow=nrow, ncol=ncol)
CALL GetInvMat(ans(1:nrow, 1:ncol))
END PROCEDURE LagrangeCoeff_Pyramid4_

!----------------------------------------------------------------------------
!                                                    QuadratureNumber_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadratureNumber_Pyramid
ans = QuadratureNumber_Line(order=p, quadType=quadType1) &
      * QuadratureNumber_Line(order=q, quadType=quadType2) &
      * QuadratureNumber_Line(order=r, quadType=GaussJacobi)
END PROCEDURE QuadratureNumber_Pyramid

!----------------------------------------------------------------------------
!                                                    QuadraturePoint_Pyramid1
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid1
INTEGER(I4B) :: nrow, ncol

ncol = QuadratureNumber_Pyramid(p=order, q=order, r=order, &
                                quadType1=quadType, quadType2=quadType)
ALLOCATE (ans(4, ncol))
CALL QuadraturePoint_Pyramid1_(order=order, quadType=quadType, &
                               refPyramid=refPyramid, xij=xij, ans=ans, &
                               nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Pyramid1

!----------------------------------------------------------------------------
!                                                    QuadraturePoint_Pyramid2
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid2
INTEGER(I4B) :: nrow, ncol

ALLOCATE (ans(4, nips(1)**3))
CALL QuadraturePoint_Pyramid2_(nips=nips, quadType=quadType, &
                               refPyramid=refPyramid, xij=xij, ans=ans, &
                               nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Pyramid2

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pyramid1_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid1_
CALL QuadraturePoint_Pyramid3_(p=order, q=order, r=order, &
                               quadType1=quadType, quadType2=quadType, &
                               refPyramid=refPyramid, xij=xij, ans=ans, &
                               nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Pyramid1_

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pyramid2_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid2_
CALL QuadraturePoint_Pyramid4_(nipsx=nips, nipsy=nips, nipsz=nips, &
                               quadType1=quadType, quadType2=quadType, &
                               refPyramid=refPyramid, xij=xij, ans=ans, &
                               nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Pyramid2_

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pyramid3_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid3_
INTEGER(I4B) :: nipsx(1), nipsy(1), nipsz(1)

nipsx(1) = QuadratureNumber_Line(order=p, quadType=quadType1)
nipsy(1) = QuadratureNumber_Line(order=q, quadType=quadType2)
nipsz(1) = QuadratureNumber_Line(order=r, quadType=GaussJacobi)

CALL QuadraturePoint_Pyramid4_(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                               quadType1=quadType1, quadType2=quadType2, &
                               refPyramid=refPyramid, xij=xij, &
                               alpha1=alpha1, beta1=beta1, lambda1=lambda1, &
                               alpha2=alpha2, beta2=beta2, lambda2=lambda2, &
                               ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Pyramid3_

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pyramid4_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid4_
REAL(DFP) :: qx(2, nipsx(1)), qy(2, nipsy(1)), zz(nipsz(1)), wz(nipsz(1)), &
             vert(3, 5), shp(4), base(3), jac(3, 3), a, b
INTEGER(I4B) :: ii, jj, kk

CALL QuadraturePoint_Line_(nips=nipsx, quadType=quadType1, &
                           layout="INCREASING", alpha=alpha1, beta=beta1, &
                           lambda=lambda1, ans=qx, nrow=nrow, ncol=ncol)
CALL QuadraturePoint_Line_(nips=nipsy, quadType=quadType2, &
                           layout="INCREASING", alpha=alpha2, beta=beta2, &
                           lambda=lambda2, ans=qy, nrow=nrow, ncol=ncol)

! Rule on [0, 1] for the weight (1-z)^2
CALL JacobiGaussQuadrature(n=nipsz(1), alpha=2.0_DFP, beta=0.0_DFP, pt=zz, &
                           wt=wz)
zz = 0.5_DFP * (1.0_DFP + zz)
wz = 0.125_DFP * wz

IF (PRESENT(xij)) THEN
  vert = xij(1:3, 1:5)
ELSE
  vert = RefCoord_Pyramid(refPyramid)
END IF

nrow = 4
ncol = 0

! A point is (1-z) * base(a, b) + z * apex, where base is the bilinear map
! of the base. The jacobian of this map is (1-z)^2 * det(jac).
DO kk = 1, nipsz(1)
  DO jj = 1, nipsy(1)
    b = qy(1, jj)
    DO ii = 1, nipsx(1)
      a = qx(1, ii)
      ncol = ncol + 1

      shp = 0.25_DFP * [(1.0_DFP - a) * (1.0_DFP - b), &
                        (1.0_DFP + a) * (1.0_DFP - b), &
                        (1.0_DFP + a) * (1.0_DFP + b), &
                        (1.0_DFP - a) * (1.0_DFP + b)]
      base = MATMUL(vert(:, 1:4), shp)

      shp = 0.25_DFP * [b - 1.0_DFP, 1.0_DFP - b, 1.0_DFP + b, -1.0_DFP - b]
      jac(:, 1) = MATMUL(vert(:, 1:4), shp)
      shp = 0.25_DFP * [a - 1.0_DFP, -1.0_DFP - a, 1.0_DFP + a, 1.0_DFP - a]
      jac(:, 2) = MATMUL(vert(:, 1:4), shp)
      jac(:, 3) = vert(:, 5) - base

      ans(1:3, ncol) = (1.0_DFP - zz(kk)) * base + zz(kk) * vert(:, 5)
      ans(4, ncol) = qx(2, ii) * qy(2, jj) * wz(kk) * ABS(Det3(jac))
    END DO
  END DO
END DO
END PROCEDURE QuadraturePoint_Pyramid4_

!----------------------------------------------------------------------------
!                                              TensorQuadraturePoint_Pyramid1
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Pyramid1
ans = QuadraturePoint_Pyramid1(order=order, quadType=quadType, &
                               refPyramid=refPyramid, xij=xij)
END PROCEDURE TensorQuadraturePoint_Pyramid1

!----------------------------------------------------------------------------
!                                              TensorQuadraturePoint_Pyramid2
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Pyramid2
INTEGER(I4B) :: nrow, ncol

ALLOCATE (ans(4, nipsx(1) * nipsy(1) * nipsz(1)))
CALL QuadraturePoint_Pyramid4_(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                               quadType1=quadType, quadType2=quadType, &
                               refPyramid=refPyramid, xij=xij, ans=ans, &
                               nrow=nrow, ncol=ncol)
END PROCEDURE TensorQuadraturePoint_Pyramid2

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Pyramid1
INTEGER(I4B) :: tsize
ans = 0.0_DFP
CALL LagrangeEvalAll_Pyramid1_(order=order, x=x, xij=xij, ans=ans, &
                               tsize=tsize, refPyramid=refPyramid, &
                               coeff=coeff, firstCall=firstCall, &
                               basisType=basisType, alpha=alpha, &
                               beta=beta, lambda=lambda)
END PROCEDURE LagrangeEvalAll_Pyramid1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Pyramid1_
REAL(DFP) :: ans0(1, SIZE(xij, 2))
INTEGER(I4B) :: nrow

CALL LagrangeEvalAll_Pyramid2_(order=order, x=RESHAPE(x, [3, 1]), xij=xij, &
                               ans=ans0, nrow=nrow, ncol=tsize, &
                               refPyramid=refPyramid, coeff=coeff, &
                               firstCall=firstCall, basisType=basisType, &
                               alpha=alpha, beta=beta, lambda=lambda)
ans(1:tsize) = ans0(1, 1:tsize)
END PROCEDURE LagrangeEvalAll_Pyramid1_

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Pyramid2
INTEGER(I4B) :: nrow, ncol
ans = 0.0_DFP
CALL LagrangeEvalAll_Pyramid2_(order=order, x=x, xij=xij, ans=ans, &
                   nrow=nrow, ncol=ncol, refPyramid=refPyramid, coeff=coeff, &
           firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
                               lambda=lambda)
END PROCEDURE LagrangeEvalAll_Pyramid2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Pyramid2_
CHARACTER(:), ALLOCATABLE :: refPyramid0
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), &
             phi(SIZE(x, 2), SIZE(xij, 2))

nrow = 0
ncol = 0
IF (.NOT. IsValidBasis(basisType, "LagrangeEvalAll_Pyramid2_()")) RETURN

refPyramid0 = "BIUNIT"
IF (PRESENT(refPyramid)) refPyramid0 = refPyramid

CALL GetCoeff(order=order, xij=xij, refPyramid=refPyramid0, coeff=coeff, &
              firstCall=firstCall, ans=coeff0)
CALL OrthogonalBasis_Pyramid_(order=order, xij=x, refPyramid=refPyramid0, &
                              ans=phi, nrow=nrow, ncol=ncol)
ans(1:nrow, 1:ncol) = MATMUL(phi, coeff0)
END PROCEDURE LagrangeEvalAll_Pyramid2_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Pyramid1
INTEGER(I4B) :: dim1, dim2, dim3
ans = 0.0_DFP
CALL LagrangeGradientEvalAll_Pyramid1_(order=order, x=x, xij=xij, ans=ans, &
        dim1=dim1, dim2=dim2, dim3=dim3, refPyramid=refPyramid, coeff=coeff, &
           firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
                                       lambda=lambda)
END PROCEDURE LagrangeGradientEvalAll_Pyramid1

!----------------------------------------------------------------------------
!                                             LagrangeGradientEvalAll_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Pyramid1_
CHARACTER(:), ALLOCATABLE :: refPyramid0
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), &
             dphi(SIZE(x, 2), SIZE(xij, 2), 3)
INTEGER(I4B) :: idim

dim1 = 0
dim2 = 0
dim3 = 0
IF (.NOT. IsValidBasis( &
    basisType, "LagrangeGradientEvalAll_Pyramid1_()")) RETURN

refPyramid0 = "BIUNIT"
IF (PRESENT(refPyramid)) refPyramid0 = refPyramid

CALL GetCoeff(order=order, xij=xij, refPyramid=refPyramid0, coeff=coeff, &
              firstCall=firstCall, ans=coeff0)
CALL OrthogonalBasisGradient_Pyramid_(order=order, xij=x, &
                                      refPyramid=refPyramid0, ans=dphi, &
                                      dim1=dim1, dim2=dim2, dim3=dim3)
DO idim = 1, dim3
  ans(1:dim1, 1:dim2, idim) = MATMUL(dphi(:, :, idim), coeff0)
END DO
END PROCEDURE LagrangeGradientEvalAll_Pyramid1_

!----------------------------------------------------------------------------
!                                                     OrthogonalBasis_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasis_Pyramid
INTEGER(I4B) :: nrow, ncol
CALL OrthogonalBasis_Pyramid_(order=order, xij=xij, refPyramid=refPyramid, &
                              ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE OrthogonalBasis_Pyramid

!----------------------------------------------------------------------------
!                                                    OrthogonalBasis_Pyramid_
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasis_Pyramid_
REAL(DFP) :: x(3), scale
INTEGER(I4B) :: ii

nrow = SIZE(xij, 2)
ncol = LagrangeDOF_Pyramid(order=order)

DO ii = 1, nrow
  CALL ToBiunitPyramid(xin=xij(1:3, ii), refPyramid=refPyramid, ans=x, &
                       scale=scale)
  CALL PyramidModes(order=order, x=x, val=ans(ii, 1:ncol))
END DO
END PROCEDURE OrthogonalBasis_Pyramid_

!----------------------------------------------------------------------------
!                                             OrthogonalBasisGradient_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasisGradient_Pyramid
INTEGER(I4B) :: dim1, dim2, dim3
CALL OrthogonalBasisGradient_Pyramid_(order=order, xij=xij, &
                                      refPyramid=refPyramid, ans=ans, &
                                      dim1=dim1, dim2=dim2, dim3=dim3)
END PROCEDURE OrthogonalBasisGradient_Pyramid

!----------------------------------------------------------------------------
!                                            OrthogonalBasisGradient_Pyramid_
!----------------------------------------------------------------------------

MODULE PROCEDURE OrthogonalBasisGradient_Pyramid_
REAL(DFP) :: x(3), scale, &
             val((order + 1) * (order + 2) * (2 * order + 3) / 6)
INTEGER(I4B) :: ii

dim1 = SIZE(xij, 2)
dim2 = LagrangeDOF_Pyramid(order=order)
dim3 = 3

DO ii = 1, dim1
  CALL ToBiunitPyramid(xin=xij(1:3, ii), refPyramid=refPyramid, ans=x, &
                       scale=scale)
  CALL PyramidModes(order=order, x=x, val=val, grad=ans(ii, 1:dim2, 1:3))
  ans(ii, 1:dim2, 1:2) = scale * ans(ii, 1:dim2, 1:2)
END DO
END PROCEDURE OrthogonalBasisGradient_Pyramid_

!----------------------------------------------------------------------------
!                                                             ToBiunitPyramid
!----------------------------------------------------------------------------

!> Maps a point of the reference pyramid `refPyramid` to the biunit pyramid.

PURE SUBROUTINE ToBiunitPyramid(xin, refPyramid, ans, scale)
  REAL(DFP), INTENT(IN) :: xin(3)
  !! point in `refPyramid`
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! `"UNIT"` or `"BIUNIT"`, only the first letter counts
  REAL(DFP), INTENT(OUT) :: ans(3)
  !! point in the biunit pyramid
  REAL(DFP), INTENT(OUT) :: scale
  !! derivative of the first two coordinates of the map

  CHARACTER(1) :: layout

  layout = refPyramid  ! first letter, or a blank for an empty string
  ans = xin
  scale = 1.0_DFP

  SELECT CASE (layout)
  CASE ("U", "u")
    scale = 2.0_DFP
    ans(1:2) = 2.0_DFP * xin(1:2) - 1.0_DFP
  CASE DEFAULT
    ! the point is already in the biunit pyramid
  END SELECT
END SUBROUTINE ToBiunitPyramid

!----------------------------------------------------------------------------
!                                                                PyramidModes
!----------------------------------------------------------------------------

!> Orthogonal basis of the biunit pyramid at one point.
!
! See [[OrthogonalBasis_Pyramid]] for the formula. With `r = 1 - z`,
! `u = x / r` and `v = y / r`, a function is
! `P_i(u) * P_j(v) * r**m * C(z)`. At the apex `u` and `v` are zero, which
! gives the values on the axis.

PURE SUBROUTINE PyramidModes(order, x, val, grad)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the basis
  REAL(DFP), INTENT(IN) :: x(3)
  !! point in the biunit pyramid
  REAL(DFP), INTENT(INOUT) :: val(:)
  !! values of the functions
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: grad(:, :)
  !! gradient, functions by coordinates

  REAL(DFP), DIMENSION(order + 1) :: pu, pv, dpu, dpv
  REAL(DFP), DIMENSION(order + 1, order + 1) :: pz, dpz
  REAL(DFP) :: rpow(0:order), r, u, v, t, alpha, rlow, ab
  INTEGER(I4B) :: ii, jj, kk, mm, cnt, tsize

  r = 1.0_DFP - x(3)
  t = 2.0_DFP * x(3) - 1.0_DFP
  u = 0.0_DFP
  v = 0.0_DFP
  IF (ABS(r) .GT. EPSILON(1.0_DFP)) THEN
    u = x(1) / r
    v = x(2) / r
  END IF

  rpow(0) = 1.0_DFP
  DO mm = 1, order
    rpow(mm) = rpow(mm - 1) * r
  END DO

  CALL LegendreEvalAll_(n=order, x=u, ans=pu, tsize=tsize)
  CALL LegendreEvalAll_(n=order, x=v, ans=pv, tsize=tsize)
  DO mm = 0, order
    alpha = REAL(2 * mm + 2, DFP)
    CALL JacobiEvalAll_(n=order - mm, alpha=alpha, beta=0.0_DFP, x=t, &
                        ans=pz(:, mm + 1), tsize=tsize)
  END DO

  cnt = 0
  DO ii = 0, order
    DO jj = 0, order
      mm = MAX(ii, jj)
      DO kk = 0, order - mm
        cnt = cnt + 1
        val(cnt) = pu(ii + 1) * pv(jj + 1) * rpow(mm) * pz(kk + 1, mm + 1)
      END DO
    END DO
  END DO

  IF (.NOT. PRESENT(grad)) RETURN

  CALL LegendreGradientEvalAll_(n=order, x=u, ans=dpu, tsize=tsize)
  CALL LegendreGradientEvalAll_(n=order, x=v, ans=dpv, tsize=tsize)
  DO mm = 0, order
    alpha = REAL(2 * mm + 2, DFP)
    CALL JacobiGradientEvalAll_(n=order - mm, alpha=alpha, beta=0.0_DFP, &
                                x=t, ans=dpz(:, mm + 1), tsize=tsize)
  END DO

  cnt = 0
  DO ii = 0, order
    DO jj = 0, order
      mm = MAX(ii, jj)
      ab = pu(ii + 1) * pv(jj + 1)
      ! r**(m - 1); its factors are zero for m = 0
      rlow = 0.0_DFP
      IF (mm .GT. 0) rlow = rpow(mm - 1)
      DO kk = 0, order - mm
        cnt = cnt + 1
        grad(cnt, 1) = dpu(ii + 1) * pv(jj + 1) * rlow * pz(kk + 1, mm + 1)
        grad(cnt, 2) = pu(ii + 1) * dpv(jj + 1) * rlow * pz(kk + 1, mm + 1)
        grad(cnt, 3) = u * grad(cnt, 1) + v * grad(cnt, 2) &
                       - REAL(mm, DFP) * ab * rlow * pz(kk + 1, mm + 1) &
                       + 2.0_DFP * ab * rpow(mm) * dpz(kk + 1, mm + 1)
      END DO
    END DO
  END DO
END SUBROUTINE PyramidModes

!----------------------------------------------------------------------------
!                                                               PyramidGrid
!----------------------------------------------------------------------------

!> Lists the nodes of a pyramid of order `order` in the VEFC layout.
!
! A node is the integer triple `(i, j, k)`. Layer `k = 0, ..., order` is
! parallel to the base and holds a square of nodes with
! `i, j = 0, ..., order - k`. `i` grows along the edge 1-2 and `j` along
! the edge 1-4. The apex is `(0, 0, order)`.

PURE SUBROUTINE PyramidGrid(order, grid)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the interpolation
  INTEGER(I4B), INTENT(OUT) :: grid(:, :)
  !! nodes, 3 by `LagrangeDOF_Pyramid(order)`

  INTEGER(I4B) :: vertex(3, 5), edgeCon(2, CONST_tEDGES), &
                  faceCon(2 + CONST_MAX_NODES_FACE, CONST_tFACES), &
                  square(2, MAX(order - 1, 1)**2), &
                  d1(3), d2(3), cnt, ii, kk, iface, nt, nn, nrow, ncol
  REAL(DFP) :: tri(2, (order + 1) * (order + 2) / 2)

  grid = 0
  IF (order .LE. 0) RETURN

  vertex(:, 1) = [0_I4B, 0_I4B, 0_I4B]
  vertex(:, 2) = [order, 0_I4B, 0_I4B]
  vertex(:, 3) = [order, order, 0_I4B]
  vertex(:, 4) = [0_I4B, order, 0_I4B]
  vertex(:, 5) = [0_I4B, 0_I4B, order]

  grid(:, 1:5) = vertex
  cnt = 5

  IF (order .EQ. 1) RETURN

  ! edges, from the first to the second vertex
  edgeCon = EdgeConnectivity_Pyramid(baseInterpol="LAGRANGE", &
                                     baseContinuity="H1")
  DO ii = 1, CONST_tEDGES
    d1 = (vertex(:, edgeCon(2, ii)) - vertex(:, edgeCon(1, ii))) / order
    DO kk = 1, order - 1
      cnt = cnt + 1
      grid(:, cnt) = vertex(:, edgeCon(1, ii)) + kk * d1
    END DO
  END DO

  ! base; the local axes are the edges 1-4 and 1-2 of face [1, 4, 3, 2]
  faceCon = FacetConnectivity_Pyramid(baseInterpol="LAGRANGE", &
                                      baseContinuity="H1")
  nn = (order - 1)**2
  CALL SquareNodes(n=order - 1_I4B, ans=square)
  d1 = (vertex(:, faceCon(4, 1)) - vertex(:, faceCon(3, 1))) / order
  d2 = (vertex(:, faceCon(6, 1)) - vertex(:, faceCon(3, 1))) / order
  DO ii = 1, nn
    cnt = cnt + 1
    grid(:, cnt) = vertex(:, faceCon(3, 1)) + square(1, ii) * d1 &
                   + square(2, ii) * d2
  END DO

  ! triangles; the inner nodes come after the 3 * order boundary nodes
  nt = (order + 1) * (order + 2) / 2
  CALL EquidistancePoint_Triangle_(order=order, ans=tri, nrow=nrow, &
                                   ncol=ncol)
  DO iface = 2, CONST_tFACES
    d1 = (vertex(:, faceCon(4, iface)) - vertex(:, faceCon(3, iface))) / order
    d2 = (vertex(:, faceCon(5, iface)) - vertex(:, faceCon(3, iface))) / order
    DO ii = 3 * order + 1, nt
      cnt = cnt + 1
      grid(:, cnt) = vertex(:, faceCon(3, iface)) &
                     + NINT(tri(1, ii) * order) * d1 &
                     + NINT(tri(2, ii) * order) * d2
    END DO
  END DO

  ! cell, layer by layer from the base
  DO kk = 1, order - 2
    nn = order - kk - 1
    CALL SquareNodes(n=nn, ans=square)
    DO ii = 1, nn * nn
      cnt = cnt + 1
      grid(:, cnt) = [square(1, ii), square(2, ii), kk]
    END DO
  END DO
END SUBROUTINE PyramidGrid

!----------------------------------------------------------------------------
!                                                               SquareNodes
!----------------------------------------------------------------------------

!> Lists the pairs `(i, j)`, `i, j = 1, ..., n`, in the VEFC layout of a
! quadrangle.

PURE SUBROUTINE SquareNodes(n, ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! number of nodes in each direction, at least 1
  INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
  !! pairs, one per column; the first `n * n` columns are set

  REAL(DFP) :: xi(n, n), eta(n, n), temp(2, n * n)
  INTEGER(I4B) :: ii, jj

  DO CONCURRENT(ii=1:n, jj=1:n)
    xi(ii, jj) = REAL(ii, DFP)
    eta(ii, jj) = REAL(jj, DFP)
  END DO

  CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=xi, eta=eta, temp=temp, &
                                        p=n - 1_I4B, q=n - 1_I4B, &
                                        startNode=1_I4B)
  ans(1:2, 1:n * n) = NINT(temp)
END SUBROUTINE SquareNodes

!----------------------------------------------------------------------------
!                                                             FaceBasedPoints
!----------------------------------------------------------------------------

!> Interpolation points of a pyramid from the points of its faces.
!
! 1. The base gets the tensor product of the line points.
! 2. The triangles get the points of [[InterpolationPoint_Triangle_]].
! 3. Layer `k` of [[PyramidGrid]] now has a ring of known points. The points
!    inside the ring come from transfinite interpolation of the ring.
!
! So the points on the faces fit to the neighbouring elements.

SUBROUTINE FaceBasedPoints(order, ipType, lineType, ans, nrow, ncol, xij, &
                           alpha, beta, lambda)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the interpolation, at least 1
  INTEGER(I4B), INTENT(IN) :: ipType
  !! point type of the triangles
  INTEGER(I4B), INTENT(IN) :: lineType
  !! point type of the lines, with the same points on the edges
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points, one per column
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the pyramid; default is the biunit pyramid
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
  !! Jacobi and ultraspherical parameters

  REAL(DFP), PARAMETER :: biunit(2) = [-1.0_DFP, 1.0_DFP]
  REAL(DFP), PARAMETER :: unit(2) = [0.0_DFP, 1.0_DFP]

  REAL(DFP) :: pt(3, 0:order, 0:order, 0:order), line(0:order), &
               tri(2, (order + 1) * (order + 2) / 2), &
               equi(2, (order + 1) * (order + 2) / 2), &
               vert(3, 5), shapeVal(5), s, t
  INTEGER(I4B) :: grid(3, (order + 1) * (order + 2) * (2 * order + 3) / 6), &
                  faceCon(2 + CONST_MAX_NODES_FACE, CONST_tFACES), &
                  corner(3, 5), node(3), con(3), ii, jj, kk, m, iface, n1, n2

  vert = RefCoord_Pyramid("BIUNIT")
  corner = 0
  corner(1, 2:3) = order
  corner(2, 3:4) = order
  corner(3, 5) = order

  ! base
  CALL InterpolationPoint_Line_(order=order, ipType=lineType, ans=line, &
                                tsize=n1, xij=biunit, layout="INCREASING", &
                                alpha=alpha, beta=beta, lambda=lambda)
  DO jj = 0, order
    DO ii = 0, order
      pt(:, ii, jj, 0) = [line(ii), line(jj), 0.0_DFP]
    END DO
  END DO

  ! triangles; `equi` gives the position of each point in the grid
  CALL InterpolationPoint_Triangle_(order=order, ipType=ipType, ans=tri, &
                                    nrow=n1, ncol=n2, layout="VEFC", &
                                    alpha=alpha, beta=beta, lambda=lambda)
  CALL EquidistancePoint_Triangle_(order=order, ans=equi, nrow=n1, ncol=n2)
  faceCon = FacetConnectivity_Pyramid(baseInterpol="LAGRANGE", &
                                      baseContinuity="H1")
  DO iface = 2, CONST_tFACES
    con = faceCon(3:5, iface)
    DO ii = 1, n2
      node = corner(:, con(1)) &
             + NINT(equi(1, ii) * order) &
             * ((corner(:, con(2)) - corner(:, con(1))) / order) &
             + NINT(equi(2, ii) * order) &
             * ((corner(:, con(3)) - corner(:, con(1))) / order)
      pt(:, node(1), node(2), node(3)) = &
        vert(:, con(1)) + tri(1, ii) * (vert(:, con(2)) - vert(:, con(1))) &
        + tri(2, ii) * (vert(:, con(3)) - vert(:, con(1)))
    END DO
  END DO

  ! layers
  DO kk = 1, order - 2
    m = order - kk
    CALL InterpolationPoint_Line_(order=m, ipType=lineType, ans=line(0:m), &
                                  tsize=n1, xij=unit, layout="INCREASING", &
                                  alpha=alpha, beta=beta, lambda=lambda)
    DO jj = 1, m - 1
      t = line(jj)
      DO ii = 1, m - 1
        s = line(ii)
        pt(:, ii, jj, kk) = (1.0_DFP - t) * pt(:, ii, 0, kk) &
                            + t * pt(:, ii, m, kk) &
                            + (1.0_DFP - s) * pt(:, 0, jj, kk) &
                            + s * pt(:, m, jj, kk) &
                            - (1.0_DFP - t) * ((1.0_DFP - s) &
                                               * pt(:, 0, 0, kk) &
                                               + s * pt(:, m, 0, kk)) &
                            - t * ((1.0_DFP - s) * pt(:, 0, m, kk) &
                                   + s * pt(:, m, m, kk))
      END DO
    END DO
  END DO

  CALL PyramidGrid(order=order, grid=grid)
  nrow = 3
  IF (PRESENT(xij)) nrow = SIZE(xij, 1)
  ncol = SIZE(grid, 2)

  DO ii = 1, ncol
    node = grid(:, ii)
    IF (PRESENT(xij)) THEN
      shapeVal = PyramidShape(pt(:, node(1), node(2), node(3)))
      ans(1:nrow, ii) = MATMUL(xij(1:nrow, 1:5), shapeVal)
    ELSE
      ans(1:3, ii) = pt(:, node(1), node(2), node(3))
    END IF
  END DO
END SUBROUTINE FaceBasedPoints

!----------------------------------------------------------------------------
!                                                                PyramidShape
!----------------------------------------------------------------------------

!> Linear shape functions of the biunit pyramid at the point `x`.

PURE FUNCTION PyramidShape(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(3)
  !! point in the biunit pyramid
  REAL(DFP) :: ans(5)
  !! values of the 5 shape functions

  REAL(DFP) :: h, scale

  h = 1.0_DFP - x(3)
  ans = 0.0_DFP
  ans(5) = x(3)
  IF (h .LE. EPSILON(1.0_DFP)) RETURN

  scale = 0.25_DFP / h
  ans(1) = (h - x(1)) * (h - x(2)) * scale
  ans(2) = (h + x(1)) * (h - x(2)) * scale
  ans(3) = (h + x(1)) * (h + x(2)) * scale
  ans(4) = (h - x(1)) * (h + x(2)) * scale
END FUNCTION PyramidShape

!----------------------------------------------------------------------------
!                                                          PyramidGridShape
!----------------------------------------------------------------------------

!> Linear shape functions of a pyramid at a node of [[PyramidGrid]].
!
! These are the rational functions of the 5 node pyramid. On the nodes
! they need no special case near the apex, because layer `k = order` only
! has the apex. Order 0 gives the values at the centroid.

PURE FUNCTION PyramidGridShape(order, node) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the interpolation
  INTEGER(I4B), INTENT(IN) :: node(3)
  !! node `(i, j, k)`
  REAL(DFP) :: ans(5)
  !! values of the 5 shape functions

  REAL(DFP) :: ri, rj, rm, scale

  IF (order .EQ. 0) THEN
    ans(1:4) = 0.1875_DFP
    ans(5) = 0.25_DFP
    RETURN
  END IF

  ans = 0.0_DFP
  ans(5) = REAL(node(3), DFP) / REAL(order, DFP)
  IF (node(3) .EQ. order) RETURN

  ri = REAL(node(1), DFP)
  rj = REAL(node(2), DFP)
  rm = REAL(order - node(3), DFP)
  scale = 1.0_DFP / (REAL(order, DFP) * rm)

  ans(1) = (rm - ri) * (rm - rj) * scale
  ans(2) = ri * (rm - rj) * scale
  ans(3) = ri * rj * scale
  ans(4) = (rm - ri) * rj * scale
END FUNCTION PyramidGridShape

!----------------------------------------------------------------------------
!                                                                IsValidBasis
!----------------------------------------------------------------------------

! The Lagrange functions of a pyramid are written in the orthogonal basis.
! Monomial, the default of the other elements, is accepted for generic code.
FUNCTION IsValidBasis(basisType, routine) RESULT(ans)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
  !! basis type given by the user
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT) :: ans
  !! false if `basisType` is not supported, after an error message

  ans = .TRUE.
  IF (.NOT. PRESENT(basisType)) RETURN
  ans = basisType .EQ. Monomial .OR. basisType .EQ. Orthogonal
  IF (ans) RETURN
  CALL ErrorMsg(msg="A pyramid supports only basisType Orthogonal and "// &
                "Monomial, but basisType="//ToString(basisType), &
                routine=routine, unitno=stderr, line=__LINE__, &
                file=__FILE__)
END FUNCTION IsValidBasis

!----------------------------------------------------------------------------
!                                                                    GetCoeff
!----------------------------------------------------------------------------

SUBROUTINE GetCoeff(order, xij, refPyramid, coeff, firstCall, ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the Lagrange functions
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! interpolation points, one column per point
  CHARACTER(*), INTENT(IN) :: refPyramid
  !! reference pyramid of `xij`
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
  !! stored coefficients
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
  !! if true (default), compute the coefficients and store them in `coeff`
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! coefficients, `SIZE(xij, 2)` by `SIZE(xij, 2)`

  LOGICAL(LGT) :: isStored
  INTEGER(I4B) :: nrow, ncol

  isStored = .FALSE.
  IF (PRESENT(firstCall)) isStored = .NOT. firstCall
  isStored = isStored .AND. PRESENT(coeff)

  IF (isStored) THEN
    ans = coeff
    RETURN
  END IF

  CALL LagrangeCoeff_Pyramid4_(order=order, xij=xij, refPyramid=refPyramid, &
                               ans=ans, nrow=nrow, ncol=ncol)
  IF (PRESENT(coeff)) coeff = ans
END SUBROUTINE GetCoeff

!----------------------------------------------------------------------------
!                                                                        Det3
!----------------------------------------------------------------------------

PURE FUNCTION Det3(a) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(3, 3)
  !! matrix
  REAL(DFP) :: ans
  !! determinant of `a`

  ans = a(1, 1) * (a(2, 2) * a(3, 3) - a(2, 3) * a(3, 2)) &
        - a(1, 2) * (a(2, 1) * a(3, 3) - a(2, 3) * a(3, 1)) &
        + a(1, 3) * (a(2, 1) * a(3, 2) - a(2, 2) * a(3, 1))
END FUNCTION Det3

END SUBMODULE Methods

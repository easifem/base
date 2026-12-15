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

SUBMODULE(PrismInterpolationUtility) Methods
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE ErrorHandling, ONLY: ErrorMsg
USE GE_CompRoutineMethods, ONLY: GetInvMat
USE GE_LUMethods, ONLY: GetLU
USE GE_LUMethods, ONLY: LUSolve
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: Triangle3
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde_
USE LineInterpolationUtility, ONLY: HeirarchicalBasisGradient_Line_
USE LineInterpolationUtility, ONLY: HeirarchicalBasis_Line_
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line_
USE LineInterpolationUtility, ONLY: OrthogonalBasisGradient_Line_
USE LineInterpolationUtility, ONLY: OrthogonalBasis_Line_
USE LineInterpolationUtility, ONLY: QuadratureNumber_Line
USE LineInterpolationUtility, ONLY: QuadraturePoint_Line_
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE ReferencePrism_Method, ONLY: GetEdgeConnectivity_Prism
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE StringUtility, ONLY: UpperCase
USE TriangleInterpolationUtility, ONLY: Dubiner_Triangle_
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle_
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasisGradient_Triangle_
USE TriangleInterpolationUtility, ONLY: HeirarchicalBasis_Triangle_
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle_
USE TriangleInterpolationUtility, ONLY: LagrangeDegree_Triangle_
USE TriangleInterpolationUtility, ONLY: OrthogonalBasisGradient_Triangle_
USE TriangleInterpolationUtility, ONLY: QuadratureNumber_Triangle
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle_
USE TriangleInterpolationUtility, ONLY: TensorQuadraturePoint_Triangle_
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: maxQuadOrder = 40
!! highest order tried by QuadraturePoint_Prism2_ and _Prism4_

CONTAINS

!----------------------------------------------------------------------------
!                                                     EdgeConnectivity_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE EdgeConnectivity_Prism
CALL GetEdgeConnectivity_Prism(con=ans)
END PROCEDURE EdgeConnectivity_Prism

!----------------------------------------------------------------------------
!                                                 FacetConnectivity_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetConnectivity_Prism
!! ans
ans(:, 1) = [3, Triangle3, 1, 3, 2, 0]
ans(:, 2) = [4, Quadrangle4, 2, 3, 6, 5]
ans(:, 3) = [4, Quadrangle4, 1, 2, 5, 4]
ans(:, 4) = [4, Quadrangle4, 1, 4, 6, 3]
ans(:, 5) = [3, Triangle3, 4, 5, 6, 0]
END PROCEDURE FacetConnectivity_Prism

!----------------------------------------------------------------------------
!                                                       RefElemDomain_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE RefElemDomain_Prism
CHARACTER(4) :: key

ans = ""

IF (UpperCase(TRIM(ADJUSTL(baseContinuity))) .NE. "H1") THEN
  CALL ErrorMsg(msg="No case found for baseContinuity="// &
                TRIM(baseContinuity)//", returning an empty name", &
                file=__FILE__, routine="RefElemDomain_Prism()", &
                line=__LINE__, unitno=stderr)
  RETURN
END IF

! Names shorter than four letters are padded with blanks, so they do not
! match any case below.
key = UpperCase(ADJUSTL(baseInterpol))

SELECT CASE (key)
CASE ("LAGR", "SERE", "HERM")
  ans = "UNIT"
CASE ("HIER", "HEIR", "ORTH")
  ans = "BIUNIT"
CASE DEFAULT
  CALL ErrorMsg(msg="No case found for baseInterpol="// &
                TRIM(baseInterpol)//", returning an empty name", &
                file=__FILE__, routine="RefElemDomain_Prism()", &
                line=__LINE__, unitno=stderr)
END SELECT
END PROCEDURE RefElemDomain_Prism

!----------------------------------------------------------------------------
!                                                     LagrangeDegree_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDegree_Prism
INTEGER(I4B) :: ii, jj, kk, ll

ALLOCATE (ans(LagrangeDOF_Prism(order=order), 3))

ll = 0
DO kk = 0, order
  DO jj = 0, order
    DO ii = 0, order - jj
      ll = ll + 1
      ans(ll, 1) = ii
      ans(ll, 2) = jj
      ans(ll, 3) = kk
    END DO
  END DO
END DO

END PROCEDURE LagrangeDegree_Prism

!----------------------------------------------------------------------------
!                                                        LagrangeDOF_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeDOF_Prism
ans = (order + 1)**2 * (order + 2) / 2_I4B
END PROCEDURE LagrangeDOF_Prism

!----------------------------------------------------------------------------
!                                                    LagrangeInDOF_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeInDOF_Prism
ans = MAX(0_I4B, (order - 1)**2 * (order - 2) / 2_I4B)
END PROCEDURE LagrangeInDOF_Prism

!----------------------------------------------------------------------------
!                                                        GetTotalDOF_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalDOF_Prism
ans = (order + 1)**2 * (order + 2) / 2_I4B
END PROCEDURE GetTotalDOF_Prism

!----------------------------------------------------------------------------
!                                                    GetTotalInDOF_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE GetTotalInDOF_Prism
ans = LagrangeInDOF_Prism(order=order)
END PROCEDURE GetTotalInDOF_Prism

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Prism
INTEGER(I4B) :: nrow, ncol
nrow = 3
IF (PRESENT(xij)) nrow = SIZE(xij, 1)
ncol = LagrangeDOF_Prism(order=order)
ALLOCATE (ans(nrow, ncol))
CALL EquidistancePoint_Prism_(order=order, ans=ans, nrow=nrow, ncol=ncol, &
                              xij=xij)
END PROCEDURE EquidistancePoint_Prism

!----------------------------------------------------------------------------
!                                                  EquidistancePoint_Prism_
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Prism_
CALL EquidistancePrismPoints(order=order, ans=ans, nrow=nrow, ncol=ncol, &
                             xij=xij)
END PROCEDURE EquidistancePoint_Prism_

!----------------------------------------------------------------------------
!                                            EquidistanceInPoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistanceInPoint_Prism
REAL(DFP), ALLOCATABLE :: temp(:, :)
INTEGER(I4B) :: tdof, tin

temp = EquidistancePoint_Prism(order=order, xij=xij)
tdof = LagrangeDOF_Prism(order=order)
tin = LagrangeInDOF_Prism(order=order)
ans = temp(:, tdof - tin + 1:tdof)
END PROCEDURE EquidistanceInPoint_Prism

!----------------------------------------------------------------------------
!                                                  InterpolationPoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Prism
REAL(DFP), ALLOCATABLE :: temp(:, :)
INTEGER(I4B) :: nrow, ncol

nrow = 3
IF (PRESENT(xij)) nrow = SIZE(xij, 1)
ALLOCATE (temp(nrow, LagrangeDOF_Prism(order=order)))

CALL InterpolationPoint_Prism_(order=order, ipType=ipType, ans=temp, &
                               nrow=nrow, ncol=ncol, layout=layout, &
                               xij=xij, alpha=alpha, beta=beta, lambda=lambda)

nodecoord = temp(1:nrow, 1:ncol)
END PROCEDURE InterpolationPoint_Prism

!----------------------------------------------------------------------------
!                                                 InterpolationPoint_Prism_
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Prism_
CALL PrismPoints(order=order, ipType=ipType, ans=ans, nrow=nrow, &
                 ncol=ncol, xij=xij, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE InterpolationPoint_Prism_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism1
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Prism1_(order=order, i=i, xij=xij, ans=ans, &
                           tsize=tsize)
END PROCEDURE LagrangeCoeff_Prism1

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism2
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Prism2_(order=order, i=i, v=v, &
                           isVandermonde=.TRUE., ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Prism2

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism3
INTEGER(I4B) :: tsize
CALL LagrangeCoeff_Prism3_(order=order, i=i, v=v, ipiv=ipiv, &
                           ans=ans, tsize=tsize)
END PROCEDURE LagrangeCoeff_Prism3

!----------------------------------------------------------------------------
!                                                    LagrangeCoeff_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism4
INTEGER(I4B) :: nrow, ncol

CALL LagrangeCoeff_Prism4_(order=order, xij=xij, basisType=basisType, &
                   refPrism=refPrism, alpha=alpha, beta=beta, lambda=lambda, &
                           ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE LagrangeCoeff_Prism4

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Prism1_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism1_
REAL(DFP), DIMENSION(SIZE(xij, 2), SIZE(xij, 2)) :: V
INTEGER(I4B), DIMENSION(SIZE(xij, 2)) :: ipiv
INTEGER(I4B), ALLOCATABLE :: degree(:, :)
INTEGER(I4B) :: info, nrow, ncol

tsize = SIZE(xij, 2)

ipiv = 0_I4B; ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP

degree = LagrangeDegree_Prism(order=order)
CALL LagrangeVandermonde_(xij=xij, degree=degree, ans=V, nrow=nrow, &
                          ncol=ncol)

CALL GetLU(A=V, IPIV=ipiv, info=info)

CALL LUSolve(A=V, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Prism1_

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Prism2_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism2_
REAL(DFP), DIMENSION(SIZE(v, 1), SIZE(v, 2)) :: vtemp
INTEGER(I4B), DIMENSION(SIZE(v, 1)) :: ipiv
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

vtemp = v; ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP; ipiv = 0_I4B
CALL GetLU(A=vtemp, IPIV=ipiv, info=info)
CALL LUSolve(A=vtemp, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Prism2_

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Prism3_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism3_
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP
CALL LUSolve(A=v, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Prism3_

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Prism4_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism4_
INTEGER(I4B) :: basisType0

basisType0 = polyopt%Monomial
IF (PRESENT(basisType)) basisType0 = basisType

CALL BasisEvalAll_Prism(order=order, x=xij, basisType=basisType0, &
                        refPrism=RefName(refPrism), ans=ans, nrow=nrow, &
                        ncol=ncol)

CALL GetInvMat(ans(1:nrow, 1:ncol))
END PROCEDURE LagrangeCoeff_Prism4_

!----------------------------------------------------------------------------
!                                                     QuadratureNumber_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadratureNumber_Prism
ans = QuadratureNumber_Triangle(order=orderxy, quadType=quadType1) &
      * QuadratureNumber_Line(order=orderz, quadType=quadType2)
END PROCEDURE QuadratureNumber_Prism

!----------------------------------------------------------------------------
!                                                      QuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism1
INTEGER(I4B) :: nrow, ncol

nrow = QuadratureRows(xij=xij)
ncol = QuadratureNumber_Prism(orderxy=order, orderz=order, &
                              quadType1=quadType, quadType2=quadType)
ALLOCATE (ans(nrow, ncol))
CALL QuadraturePoint_Prism1_(order=order, quadType=quadType, &
                             refPrism=refPrism, xij=xij, ans=ans, &
                             nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Prism1

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism1_
CALL QuadraturePoint_Prism3_(orderxy=order, orderz=order, &
                             quadType1=quadType, quadType2=quadType, &
                             refPrism=refPrism, xij=xij, ans=ans, &
                             nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Prism1_

!----------------------------------------------------------------------------
!                                                      QuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism2
INTEGER(I4B) :: nrow, ncol

ALLOCATE (ans(QuadratureRows(xij=xij), nips(1)))
CALL QuadraturePoint_Prism2_(nips=nips, quadType=quadType, &
                             refPrism=refPrism, xij=xij, ans=ans, &
                             nrow=nrow, ncol=ncol)

! no rule has nips(1) points
IF (ncol .EQ. 0) THEN
  DEALLOCATE (ans)
  ALLOCATE (ans(QuadratureRows(xij=xij), 0))
END IF
END PROCEDURE QuadraturePoint_Prism2

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism2_
INTEGER(I4B) :: order, tsize

nrow = 0
ncol = 0

DO order = 0, maxQuadOrder
  tsize = QuadratureNumber_Prism(orderxy=order, orderz=order, &
                                 quadType1=quadType, quadType2=quadType)
  IF (tsize .EQ. nips(1)) THEN
    CALL QuadraturePoint_Prism1_(order=order, quadType=quadType, &
                                 refPrism=refPrism, xij=xij, ans=ans, &
                                 nrow=nrow, ncol=ncol)
    RETURN
  END IF
END DO

CALL ErrorMsg(msg="No quadrature rule of the prism has this number of "// &
              "points; try TensorQuadraturePoint_Prism() instead", &
              file=__FILE__, routine="QuadraturePoint_Prism2_()", &
              line=__LINE__, unitno=stderr)
END PROCEDURE QuadraturePoint_Prism2_

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism3_
INTEGER(I4B) :: nips(1)

nips(1) = QuadratureNumber_Line(order=orderz, quadType=quadType2)
CALL TriangleLineQuadrature(orderxy=orderxy, nipsz=nips, &
                            quadType1=quadType1, quadType2=quadType2, &
                            refPrism=refPrism, ans=ans, nrow=nrow, &
                            ncol=ncol, xij=xij, alpha=alpha, beta=beta, &
                            lambda=lambda)
END PROCEDURE QuadraturePoint_Prism3_

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism4_
INTEGER(I4B) :: order, tsize

nrow = 0
ncol = 0

DO order = 0, maxQuadOrder
  tsize = QuadratureNumber_Triangle(order=order, quadType=quadType1)
  IF (tsize .EQ. nipsxy(1)) THEN
    CALL TriangleLineQuadrature(orderxy=order, nipsz=nipsz, &
                                quadType1=quadType1, quadType2=quadType2, &
                                refPrism=refPrism, ans=ans, nrow=nrow, &
                                ncol=ncol, xij=xij, alpha=alpha, &
                                beta=beta, lambda=lambda)
    RETURN
  END IF
END DO

CALL ErrorMsg(msg="No quadrature rule of the triangle has nipsxy points", &
              file=__FILE__, routine="QuadraturePoint_Prism4_()", &
              line=__LINE__, unitno=stderr)
END PROCEDURE QuadraturePoint_Prism4_

!----------------------------------------------------------------------------
!                                                TensorQuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Prism1
INTEGER(I4B) :: nipsx(1), nipsy(1), nipsz(1)

! The triangle rule is a collapsed product of a Gauss-Lobatto rule in x
! (exact to degree 2 * nipsx - 3) and a Gauss-Jacobi-Radau rule in y
! (exact to degree 2 * nipsy - 2).
nipsy(1) = 1_I4B + (order + 1_I4B) / 2_I4B
nipsx(1) = nipsy(1) + 1_I4B
nipsz(1) = QuadratureNumber_Line(order=order, quadType=quadType)
ans = TensorQuadraturePoint_Prism2(nipsx=nipsx, nipsy=nipsy, nipsz=nipsz, &
                                   quadType=quadType, refPrism=refPrism, &
                                   xij=xij)
END PROCEDURE TensorQuadraturePoint_Prism1

!----------------------------------------------------------------------------
!                                                TensorQuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Prism2
REAL(DFP), ALLOCATABLE :: tri(:, :), lin(:, :)
INTEGER(I4B) :: nrow, ncol

ALLOCATE (tri(3, nipsx(1) * nipsy(1)))
CALL TensorQuadraturePoint_Triangle_(nipsx=nipsx, nipsy=nipsy, &
                                     quadType=quadType, refTriangle="UNIT", &
                                     ans=tri, nrow=nrow, ncol=ncol)

ALLOCATE (lin(2, nipsz(1)))
CALL UnitLineQuadrature(nips=nipsz, quadType=quadType, ans=lin)

ALLOCATE (ans(QuadratureRows(xij=xij), nipsx(1) * nipsy(1) * nipsz(1)))
CALL TensorQuadrature(tri=tri, lin=lin, refPrism=refPrism, ans=ans, &
                      nrow=nrow, ncol=ncol, xij=xij)
END PROCEDURE TensorQuadraturePoint_Prism2

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Prism1
INTEGER(I4B) :: tsize
ans = 0.0_DFP
CALL LagrangeEvalAll_Prism1_(order=order, x=x, xij=xij, ans=ans, &
           tsize=tsize, refPrism=refPrism, coeff=coeff, firstCall=firstCall, &
                   basisType=basisType, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE LagrangeEvalAll_Prism1

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Prism1_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Prism1_
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), xx(1, SIZE(xij, 2)), &
             x31(3, 1)
INTEGER(I4B) :: basisType0, nrow, ncol

tsize = SIZE(xij, 2)
basisType0 = polyopt%Monomial
IF (PRESENT(basisType)) basisType0 = basisType

CALL GetCoeff(order=order, xij=xij, basisType=basisType0, &
              refPrism=refPrism, coeff=coeff, firstCall=firstCall, &
              ans=coeff0)

x31(1:3, 1) = x(1:3)
CALL BasisEvalAll_Prism(order=order, x=x31, basisType=basisType0, &
                        refPrism=RefName(refPrism), ans=xx, nrow=nrow, &
                        ncol=ncol)

ans(1:tsize) = MATMUL(xx(1, 1:tsize), coeff0)
END PROCEDURE LagrangeEvalAll_Prism1_

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Prism2
INTEGER(I4B) :: nrow, ncol
ans = 0.0_DFP
CALL LagrangeEvalAll_Prism2_(order=order, x=x, xij=xij, ans=ans, nrow=nrow, &
             ncol=ncol, refPrism=refPrism, coeff=coeff, firstCall=firstCall, &
                   basisType=basisType, alpha=alpha, beta=beta, lambda=lambda)
END PROCEDURE LagrangeEvalAll_Prism2

!----------------------------------------------------------------------------
!                                                  LagrangeEvalAll_Prism2_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Prism2_
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), &
             xx(SIZE(x, 2), SIZE(xij, 2))
INTEGER(I4B) :: basisType0, ii, jj

nrow = SIZE(x, 2)
ncol = SIZE(xij, 2)
basisType0 = polyopt%Monomial
IF (PRESENT(basisType)) basisType0 = basisType

CALL GetCoeff(order=order, xij=xij, basisType=basisType0, &
              refPrism=refPrism, coeff=coeff, firstCall=firstCall, &
              ans=coeff0)

CALL BasisEvalAll_Prism(order=order, x=x, basisType=basisType0, &
                        refPrism=RefName(refPrism), ans=xx, nrow=ii, &
                        ncol=jj)

ans(1:nrow, 1:ncol) = MATMUL(xx, coeff0)
END PROCEDURE LagrangeEvalAll_Prism2_

!----------------------------------------------------------------------------
!                                             LagrangeGradientEvalAll_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Prism1
INTEGER(I4B) :: dim1, dim2, dim3
ans = 0.0_DFP
CALL LagrangeGradientEvalAll_Prism1_(order=order, x=x, xij=xij, ans=ans, &
            dim1=dim1, dim2=dim2, dim3=dim3, refPrism=refPrism, coeff=coeff, &
           firstCall=firstCall, basisType=basisType, alpha=alpha, beta=beta, &
                                     lambda=lambda)
END PROCEDURE LagrangeGradientEvalAll_Prism1

!----------------------------------------------------------------------------
!                                          LagrangeGradientEvalAll_Prism1_
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Prism1_
REAL(DFP) :: coeff0(SIZE(xij, 2), SIZE(xij, 2)), &
             dxx(SIZE(x, 2), SIZE(xij, 2), 3)
INTEGER(I4B) :: basisType0, ii, jj, kk

dim1 = SIZE(x, 2)
dim2 = SIZE(xij, 2)
dim3 = 3
basisType0 = polyopt%Monomial
IF (PRESENT(basisType)) basisType0 = basisType

CALL GetCoeff(order=order, xij=xij, basisType=basisType0, &
              refPrism=refPrism, coeff=coeff, firstCall=firstCall, &
              ans=coeff0)

CALL BasisGradientEvalAll_Prism(order=order, x=x, basisType=basisType0, &
                                refPrism=RefName(refPrism), ans=dxx, &
                                dim1=ii, dim2=jj, dim3=kk)

DO kk = 1, 3
  ans(1:dim1, 1:dim2, kk) = MATMUL(dxx(:, :, kk), coeff0)
END DO
END PROCEDURE LagrangeGradientEvalAll_Prism1_

!----------------------------------------------------------------------------
!                                                                RefName
!----------------------------------------------------------------------------

!> Returns `"BIUNIT"` if `refPrism` starts with B, otherwise `"UNIT"`.
!
! The default, when `refPrism` is absent, is `"UNIT"`.

PURE FUNCTION RefName(refPrism) RESULT(ans)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
  !! name of the reference prism
  CHARACTER(:), ALLOCATABLE :: ans
  !! `"UNIT"` or `"BIUNIT"`

  ans = "UNIT"
  IF (.NOT. PRESENT(refPrism)) RETURN
  IF (LEN(refPrism) .EQ. 0) RETURN
  IF (refPrism(1:1) .EQ. "B" .OR. refPrism(1:1) .EQ. "b") ans = "BIUNIT"
END FUNCTION RefName

!----------------------------------------------------------------------------
!                                                                GetCoeff
!----------------------------------------------------------------------------

!> Returns the coefficients of the Lagrange polynomials in `ans`.
!
! If `coeff` is present and `firstCall` is true (the default), the routine
! computes the coefficients and stores them in `coeff`.
! If `coeff` is present and `firstCall` is false, it copies `coeff`.
! If `coeff` is absent, it computes the coefficients.

SUBROUTINE GetCoeff(order, xij, basisType, refPrism, coeff, firstCall, ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the Lagrange polynomials
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! interpolation points, one point per column
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis used to write the Lagrange polynomials
  CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
  !! reference prism of `xij`
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
  !! stored coefficients
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
  !! if true, compute the coefficients and store them in `coeff`
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! coefficients, `SIZE(xij, 2)` by `SIZE(xij, 2)`

  LOGICAL(LGT) :: firstCall0
  INTEGER(I4B) :: nrow, ncol, tsize

  tsize = SIZE(xij, 2)
  firstCall0 = .TRUE.
  IF (PRESENT(firstCall)) firstCall0 = firstCall

  IF (PRESENT(coeff)) THEN
    IF (firstCall0) THEN
      CALL LagrangeCoeff_Prism4_(order=order, xij=xij, basisType=basisType, &
                                 refPrism=refPrism, ans=coeff, nrow=nrow, &
                                 ncol=ncol)
    END IF
    ans(1:tsize, 1:tsize) = coeff(1:tsize, 1:tsize)
    RETURN
  END IF

  CALL LagrangeCoeff_Prism4_(order=order, xij=xij, basisType=basisType, &
                             refPrism=refPrism, ans=ans, nrow=nrow, &
                             ncol=ncol)
END SUBROUTINE GetCoeff

!----------------------------------------------------------------------------
!                                                          FactorEval_Prism
!----------------------------------------------------------------------------

!> Evaluates the triangle and line factors of the prism basis.
!
! The prism basis is the product of a triangle basis in `(x, y)` and a
! line basis in `z`, both of degree `order`.
!
! - `Monomial`: `x^i y^j` times `z^k`.
! - `Hierarchical`: hierarchical triangle basis times hierarchical line
!   basis.
! - Other values: Dubiner basis times Legendre polynomials.
!
! `tri(i, j)` is triangle function `j` at point `i`, and `lin(i, k)` is
! line function `k` at point `i`. If `dtri` and `dlin` are present, they
! hold the derivatives: `dtri(i, j, 1:2)` and `dlin(i, k, 1)`.

SUBROUTINE FactorEval_Prism(order, x, basisType, refPrism, tri, lin, &
                            dtri, dlin)
  INTEGER(I4B), INTENT(IN) :: order
  !! degree of the basis
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points, one point per column, at least 3 rows
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis family
  CHARACTER(*), INTENT(IN) :: refPrism
  !! `"UNIT"` or `"BIUNIT"`
  REAL(DFP), INTENT(INOUT) :: tri(:, :)
  !! triangle factors, `SIZE(x, 2)` by `(order+1)(order+2)/2`
  REAL(DFP), INTENT(INOUT) :: lin(:, :)
  !! line factors, `SIZE(x, 2)` by `order + 1`
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: dtri(:, :, :)
  !! derivatives of the triangle factors
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: dlin(:, :, :)
  !! derivatives of the line factors

  INTEGER(I4B) :: nt, nl, np, ii, jj, kk, n1, n2, n3
  INTEGER(I4B) :: degree((order + 1) * (order + 2) / 2, 2)

  np = SIZE(x, 2)
  nt = (order + 1) * (order + 2) / 2
  nl = order + 1

  SELECT CASE (basisType)
  CASE (polyopt%Monomial)
    CALL LagrangeDegree_Triangle_(order=order, ans=degree, nrow=n1, &
                                  ncol=n2)
    DO jj = 1, nt
      ii = degree(jj, 1)
      kk = degree(jj, 2)
      tri(1:np, jj) = x(1, 1:np)**ii * x(2, 1:np)**kk
      IF (PRESENT(dtri)) THEN
        dtri(1:np, jj, 1:2) = 0.0_DFP
        IF (ii .GT. 0) dtri(1:np, jj, 1) = ii * x(1, 1:np)**(ii - 1) &
                                           * x(2, 1:np)**kk
        IF (kk .GT. 0) dtri(1:np, jj, 2) = kk * x(1, 1:np)**ii &
                                           * x(2, 1:np)**(kk - 1)
      END IF
    END DO

    DO kk = 1, nl
      lin(1:np, kk) = x(3, 1:np)**(kk - 1)
      IF (PRESENT(dlin)) THEN
        dlin(1:np, kk, 1) = 0.0_DFP
        IF (kk .GT. 1) dlin(1:np, kk, 1) = (kk - 1) * x(3, 1:np)**(kk - 2)
      END IF
    END DO

  CASE (polyopt%Hierarchical)
    CALL HeirarchicalBasis_Triangle_(order=order, pe1=order, pe2=order, &
                                     pe3=order, xij=x(1:2, 1:np), &
                                     refTriangle=refPrism, ans=tri, &
                                     nrow=n1, ncol=n2)
    CALL HeirarchicalBasis_Line_(order=order, xij=x(3:3, 1:np), &
                                 refLine=refPrism, ans=lin, nrow=n1, &
                                 ncol=n2)
    IF (PRESENT(dtri)) THEN
      CALL HeirarchicalBasisGradient_Triangle_( &
        order=order, pe1=order, pe2=order, pe3=order, xij=x(1:2, 1:np), &
        refTriangle=refPrism, ans=dtri, tsize1=n1, tsize2=n2, tsize3=n3)
    END IF
    IF (PRESENT(dlin)) THEN
      CALL HeirarchicalBasisGradient_Line_(order=order, xij=x(3:3, 1:np), &
                                           refLine=refPrism, ans=dlin, &
                                           dim1=n1, dim2=n2, dim3=n3)
    END IF

  CASE DEFAULT
    CALL Dubiner_Triangle_(order=order, xij=x(1:2, 1:np), &
                           refTriangle=refPrism, ans=tri, nrow=n1, ncol=n2)
    CALL OrthogonalBasis_Line_(order=order, xij=x(3:3, 1:np), &
                               refLine=refPrism, &
                               basisType=polyopt%Legendre, ans=lin, &
                               nrow=n1, ncol=n2)
    IF (PRESENT(dtri)) THEN
      CALL OrthogonalBasisGradient_Triangle_(order=order, &
                                             xij=x(1:2, 1:np), &
                                             refTriangle=refPrism, &
                                             ans=dtri, tsize1=n1, &
                                             tsize2=n2, tsize3=n3)
    END IF
    IF (PRESENT(dlin)) THEN
      CALL OrthogonalBasisGradient_Line_(order=order, xij=x(3:3, 1:np), &
                                         refLine=refPrism, &
                                         basisType=polyopt%Legendre, &
                                         ans=dlin, dim1=n1, dim2=n2, &
                                         dim3=n3)
    END IF
  END SELECT
END SUBROUTINE FactorEval_Prism

!----------------------------------------------------------------------------
!                                                        BasisEvalAll_Prism
!----------------------------------------------------------------------------

!> Evaluates the prism basis at the points `x`.
!
! `ans(i, m)` is basis function `m` at point `i`. Function
! `m = (k - 1) * nt + j` is triangle factor `j` times line factor `k`.
! For the monomial basis this order is the order of
! [[LagrangeDegree_Prism]].

SUBROUTINE BasisEvalAll_Prism(order, x, basisType, refPrism, ans, nrow, &
                              ncol)
  INTEGER(I4B), INTENT(IN) :: order
  !! degree of the basis
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points, one point per column, at least 3 rows
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis family
  CHARACTER(*), INTENT(IN) :: refPrism
  !! `"UNIT"` or `"BIUNIT"`
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! values of the basis functions
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! `SIZE(x, 2)` and `LagrangeDOF_Prism(order)`

  REAL(DFP) :: tri(SIZE(x, 2), (order + 1) * (order + 2) / 2), &
               lin(SIZE(x, 2), order + 1)
  INTEGER(I4B) :: nt, jj, kk

  nt = SIZE(tri, 2)
  nrow = SIZE(x, 2)
  ncol = nt * (order + 1)

  CALL FactorEval_Prism(order=order, x=x, basisType=basisType, &
                        refPrism=refPrism, tri=tri, lin=lin)

  DO kk = 1, order + 1
    DO jj = 1, nt
      ans(1:nrow, (kk - 1) * nt + jj) = tri(:, jj) * lin(:, kk)
    END DO
  END DO
END SUBROUTINE BasisEvalAll_Prism

!----------------------------------------------------------------------------
!                                                BasisGradientEvalAll_Prism
!----------------------------------------------------------------------------

!> Evaluates the gradients of the prism basis at the points `x`.
!
! `ans(i, m, d)` is the derivative along coordinate `d` of basis function
! `m` at point `i`. The functions are ordered as in [[BasisEvalAll_Prism]].

SUBROUTINE BasisGradientEvalAll_Prism(order, x, basisType, refPrism, ans, &
                                      dim1, dim2, dim3)
  INTEGER(I4B), INTENT(IN) :: order
  !! degree of the basis
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! points, one point per column, at least 3 rows
  INTEGER(I4B), INTENT(IN) :: basisType
  !! basis family
  CHARACTER(*), INTENT(IN) :: refPrism
  !! `"UNIT"` or `"BIUNIT"`
  REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
  !! gradients of the basis functions
  INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
  !! `SIZE(x, 2)`, `LagrangeDOF_Prism(order)` and 3

  REAL(DFP) :: tri(SIZE(x, 2), (order + 1) * (order + 2) / 2), &
               lin(SIZE(x, 2), order + 1), &
               dtri(SIZE(x, 2), (order + 1) * (order + 2) / 2, 2), &
               dlin(SIZE(x, 2), order + 1, 1)
  INTEGER(I4B) :: nt, jj, kk, mm

  nt = SIZE(tri, 2)
  dim1 = SIZE(x, 2)
  dim2 = nt * (order + 1)
  dim3 = 3

  CALL FactorEval_Prism(order=order, x=x, basisType=basisType, &
                        refPrism=refPrism, tri=tri, lin=lin, dtri=dtri, &
                        dlin=dlin)

  DO kk = 1, order + 1
    DO jj = 1, nt
      mm = (kk - 1) * nt + jj
      ans(1:dim1, mm, 1) = dtri(:, jj, 1) * lin(:, kk)
      ans(1:dim1, mm, 2) = dtri(:, jj, 2) * lin(:, kk)
      ans(1:dim1, mm, 3) = tri(:, jj) * dlin(:, kk, 1)
    END DO
  END DO
END SUBROUTINE BasisGradientEvalAll_Prism

!----------------------------------------------------------------------------
!                                                               PrismPoints
!----------------------------------------------------------------------------

!> Interpolation points of a prism for any `ipType`.
!
! The routine gets the triangle points and the line points of `ipType`
! and passes them to [[OrderPrismPoints]].
! Triangle-only types (`IsaacLegendre`, `BlythPozLegendre`) use
! `GaussLegendreLobatto` points along `z`; `IsaacChebyshev` and
! `BlythPozChebyshev` use `GaussChebyshevLobatto` points.

SUBROUTINE PrismPoints(order, ipType, ans, nrow, ncol, xij, alpha, beta, &
                       lambda)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the interpolation
  INTEGER(I4B), INTENT(IN) :: ipType
  !! interpolation point type
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points, one point per column
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism; default is the unit prism
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
  !! Jacobi and ultraspherical parameters

  REAL(DFP) :: tri(2, (order + 1) * (order + 2) / 2), s(order + 1), &
               segment(2)
  INTEGER(I4B) :: nt, n1, n2, lineType

  IF (order .EQ. 0 .OR. ipType .EQ. ipopt%Center) THEN
    CALL OrderPrismPoints(order=0_I4B, tri=tri, s=s, ans=ans, nrow=nrow, &
                          ncol=ncol, xij=xij)
    RETURN
  END IF

  IF (ipType .EQ. Equidistance) THEN
    CALL EquidistancePrismPoints(order=order, ans=ans, nrow=nrow, &
                                 ncol=ncol, xij=xij)
    RETURN
  END IF

  nt = SIZE(tri, 2)
  CALL InterpolationPoint_Triangle_(order=order, ipType=ipType, ans=tri, &
                                    nrow=n1, ncol=n2, layout="VEFC", &
                                    alpha=alpha, beta=beta, lambda=lambda)

  IF (n2 .NE. nt) THEN
    CALL ErrorMsg(msg="This ipType is not available for prisms", &
                  file=__FILE__, routine="InterpolationPoint_Prism_()", &
                  line=__LINE__, unitno=stderr)
    nrow = 3
    IF (PRESENT(xij)) nrow = SIZE(xij, 1)
    ncol = 0
    RETURN
  END IF

  SELECT CASE (ipType)
  CASE (ipopt%IsaacLegendre, ipopt%BlythPozLegendre)
    lineType = ipopt%GaussLegendreLobatto
  CASE (ipopt%IsaacChebyshev, ipopt%BlythPozChebyshev)
    lineType = ipopt%GaussChebyshevLobatto
  CASE DEFAULT
    lineType = ipType
  END SELECT

  segment = [0.0_DFP, 1.0_DFP]
  CALL InterpolationPoint_Line_(order=order, ipType=lineType, xij=segment, &
                                layout="INCREASING", alpha=alpha, &
                                beta=beta, lambda=lambda, ans=s, tsize=n1)

  CALL OrderPrismPoints(order=order, tri=tri, s=s, ans=ans, nrow=nrow, &
                        ncol=ncol, xij=xij)
END SUBROUTINE PrismPoints

!----------------------------------------------------------------------------
!                                                   EquidistancePrismPoints
!----------------------------------------------------------------------------

!> Equidistant points of a prism, see [[OrderPrismPoints]].

PURE SUBROUTINE EquidistancePrismPoints(order, ans, nrow, ncol, xij)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the interpolation
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points, one point per column
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism; default is the unit prism

  REAL(DFP) :: tri(2, (order + 1) * (order + 2) / 2), s(order + 1)
  INTEGER(I4B) :: n1, n2, ii

  IF (order .GT. 0) THEN
    CALL EquidistancePoint_Triangle_(order=order, ans=tri, nrow=n1, &
                                     ncol=n2)
    DO ii = 0, order
      s(ii + 1) = REAL(ii, DFP) / REAL(order, DFP)
    END DO
  END IF

  CALL OrderPrismPoints(order=order, tri=tri, s=s, ans=ans, nrow=nrow, &
                        ncol=ncol, xij=xij)
END SUBROUTINE EquidistancePrismPoints

!----------------------------------------------------------------------------
!                                                          OrderPrismPoints
!----------------------------------------------------------------------------

!> Builds the interpolation points of a prism in the VEFC layout.
!
! The points are the products of the triangle points `tri` (in `x, y`,
! VEFC layout on the unit triangle) and the line points `s` (in `z`,
! increasing on [0, 1]). The order of the points is:
!
! 1. vertices 1 to 6,
! 2. the nodes inside the 9 edges of [[GetEdgeConnectivity_Prism]], each
!    edge from its lower to its higher vertex,
! 3. the nodes inside the faces, in the face order 1, 5, 3, 4, 2 (two
!    triangles, then three quadrangles). Each face lists its nodes in the
!    VEFC layout of the face, with the vertex order of
!    [[GetFaceConnectivity_Prism]],
! 4. the nodes inside the cell, layer by layer from the bottom; in each
!    layer in the order of the triangle points.
!
! For order 0 the single point is the centroid. The points are built on
! the unit prism and mapped to `xij`.

PURE SUBROUTINE OrderPrismPoints(order, tri, s, ans, nrow, ncol, xij)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the interpolation
  REAL(DFP), INTENT(IN) :: tri(:, :)
  !! triangle points, 2 by `(order + 1) * (order + 2) / 2`
  REAL(DFP), INTENT(IN) :: s(:)
  !! line points, `order + 1` values
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points, one point per column
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism; default is the unit prism

  REAL(DFP), ALLOCATABLE :: unitPts(:, :)
  REAL(DFP) :: grid1(MAX(order - 1, 1), MAX(order - 1, 1)), &
               grid2(MAX(order - 1, 1), MAX(order - 1, 1)), &
               quad(2, MAX(order - 1, 1)**2)
  INTEGER(I4B) :: nt, ne, cnt, aa, ii, jj, kk, iface, &
                  e1(MAX(order - 1, 1)), e2(MAX(order - 1, 1)), &
                  e3(MAX(order - 1, 1))

  nrow = 3
  IF (PRESENT(xij)) nrow = SIZE(xij, 1)

  IF (order .EQ. 0) THEN
    ncol = 1
    ALLOCATE (unitPts(3, 1))
    unitPts(:, 1) = [1.0_DFP / 3.0_DFP, 1.0_DFP / 3.0_DFP, 0.5_DFP]
    CALL MapUnitPrism(xin=unitPts, ans=ans, nrow=nrow, xij=xij)
    RETURN
  END IF

  nt = (order + 1) * (order + 2) / 2
  ne = order - 1
  ncol = LagrangeDOF_Prism(order=order)
  ALLOCATE (unitPts(3, ncol))

  ! nodes inside the triangle edges 1-2, 2-3 and 3-1, from start to end
  DO ii = 1, ne
    e1(ii) = 3 + ii
    e2(ii) = 3 + ne + ii
    e3(ii) = 3 + 2 * ne + ii
  END DO

  cnt = 0

  ! vertices
  DO aa = 1, 3
    CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(1))
  END DO
  DO aa = 1, 3
    CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(order + 1))
  END DO

  ! edges 1 to 9 of the prism
  CALL AddTriEdge(unitPts, cnt, e1, .FALSE., 1)  ! 1-2
  CALL AddTriEdge(unitPts, cnt, e3, .TRUE., 1)  ! 1-3
  CALL AddVertical(unitPts, cnt, 1)  ! 1-4
  CALL AddTriEdge(unitPts, cnt, e2, .FALSE., 1)  ! 2-3
  CALL AddVertical(unitPts, cnt, 2)  ! 2-5
  CALL AddVertical(unitPts, cnt, 3)  ! 3-6
  CALL AddTriEdge(unitPts, cnt, e1, .FALSE., order + 1)  ! 4-5
  CALL AddTriEdge(unitPts, cnt, e3, .TRUE., order + 1)  ! 4-6
  CALL AddTriEdge(unitPts, cnt, e2, .FALSE., order + 1)  ! 5-6

  ! face 1 (1, 3, 2): local (xi, eta) of the triangle is (y, x)
  DO aa = 3 + 3 * ne + 1, nt
    CALL AddPoint(unitPts, cnt, tri(2, aa), tri(1, aa), s(1))
  END DO

  ! face 5 (4, 5, 6)
  DO aa = 3 + 3 * ne + 1, nt
    CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(order + 1))
  END DO

  ! quadrangle faces 3 (1, 2, 5, 4), 4 (1, 4, 6, 3) and 2 (2, 3, 6, 5);
  ! the grid holds the indices of the nodes inside a face
  DO jj = 1, ne
    DO ii = 1, ne
      grid1(ii, jj) = REAL(ii, DFP)
      grid2(ii, jj) = REAL(jj, DFP)
    END DO
  END DO

  IF (ne .GE. 1) THEN
    CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=grid1(1:ne, 1:ne), &
                                          eta=grid2(1:ne, 1:ne), &
                                          temp=quad, p=ne - 1, q=ne - 1, &
                                          startNode=1_I4B)
  END IF

  DO iface = 1, 3
    DO kk = 1, ne * ne
      ii = NINT(quad(1, kk))
      jj = NINT(quad(2, kk))
      SELECT CASE (iface)
      CASE (1)
        ! face 3: i along 1-2, j along 1-4
        aa = e1(ii)
        CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(jj + 1))
      CASE (2)
        ! face 4: i along 1-4, j along 1-3
        aa = e3(ne + 1 - jj)
        CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(ii + 1))
      CASE DEFAULT
        ! face 2: i along 2-3, j along 2-5
        aa = e2(ii)
        CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(jj + 1))
      END SELECT
    END DO
  END DO

  ! cell
  DO kk = 1, ne
    DO aa = 3 + 3 * ne + 1, nt
      CALL AddPoint(unitPts, cnt, tri(1, aa), tri(2, aa), s(kk + 1))
    END DO
  END DO

  CALL MapUnitPrism(xin=unitPts, ans=ans, nrow=nrow, xij=xij)

CONTAINS

  PURE SUBROUTINE AddPoint(pts, n, x, y, z)
    REAL(DFP), INTENT(INOUT) :: pts(:, :)
    INTEGER(I4B), INTENT(INOUT) :: n
    REAL(DFP), INTENT(IN) :: x, y, z
    n = n + 1
    pts(1:3, n) = [x, y, z]
  END SUBROUTINE AddPoint

  PURE SUBROUTINE AddTriEdge(pts, n, edge, reverse, level)
    REAL(DFP), INTENT(INOUT) :: pts(:, :)
    INTEGER(I4B), INTENT(INOUT) :: n
    INTEGER(I4B), INTENT(IN) :: edge(:)
    LOGICAL, INTENT(IN) :: reverse
    INTEGER(I4B), INTENT(IN) :: level
    INTEGER(I4B) :: ll, idx
    DO ll = 1, ne
      idx = edge(ll)
      IF (reverse) idx = edge(ne + 1 - ll)
      CALL AddPoint(pts, n, tri(1, idx), tri(2, idx), s(level))
    END DO
  END SUBROUTINE AddTriEdge

  PURE SUBROUTINE AddVertical(pts, n, vertex)
    REAL(DFP), INTENT(INOUT) :: pts(:, :)
    INTEGER(I4B), INTENT(INOUT) :: n
    INTEGER(I4B), INTENT(IN) :: vertex
    INTEGER(I4B) :: ll
    DO ll = 1, ne
      CALL AddPoint(pts, n, tri(1, vertex), tri(2, vertex), s(ll + 1))
    END DO
  END SUBROUTINE AddVertical

END SUBROUTINE OrderPrismPoints

!----------------------------------------------------------------------------
!                                                             MapUnitPrism
!----------------------------------------------------------------------------

!> Maps points from the unit prism to the prism with vertices `xij`.
!
! The map uses the six linear shape functions of the prism. If `xij` is
! absent, the routine copies the points. If `detJ` is present, it returns
! the absolute value of the jacobian of the map at each point.

PURE SUBROUTINE MapUnitPrism(xin, ans, nrow, xij, detJ)
  REAL(DFP), INTENT(IN) :: xin(:, :)
  !! points in the unit prism, 3 rows
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! mapped points, `ans(1:nrow, 1:SIZE(xin, 2))`
  INTEGER(I4B), INTENT(IN) :: nrow
  !! number of rows written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism, one vertex per column
  REAL(DFP), OPTIONAL, INTENT(INOUT) :: detJ(:)
  !! absolute value of the jacobian at each point

  REAL(DFP) :: nn(6), dn(6, 3), jac(3, 3), x6(3, 6), l1, xi, eta, zeta
  INTEGER(I4B) :: ii, nsd

  IF (.NOT. PRESENT(xij)) THEN
    ans(1:nrow, 1:SIZE(xin, 2)) = xin(1:nrow, :)
    IF (PRESENT(detJ)) detJ(1:SIZE(xin, 2)) = 1.0_DFP
    RETURN
  END IF

  nsd = MIN(SIZE(xij, 1), 3)
  x6 = 0.0_DFP
  x6(1:nsd, 1:6) = xij(1:nsd, 1:6)

  DO ii = 1, SIZE(xin, 2)
    xi = xin(1, ii)
    eta = xin(2, ii)
    zeta = xin(3, ii)
    l1 = 1.0_DFP - xi - eta

    nn = [l1 * (1.0_DFP - zeta), xi * (1.0_DFP - zeta), &
          eta * (1.0_DFP - zeta), l1 * zeta, xi * zeta, eta * zeta]
    ans(1:nrow, ii) = MATMUL(xij(1:nrow, 1:6), nn)

    IF (PRESENT(detJ)) THEN
      dn(:, 1) = [-(1.0_DFP - zeta), 1.0_DFP - zeta, 0.0_DFP, -zeta, &
                  zeta, 0.0_DFP]
      dn(:, 2) = [-(1.0_DFP - zeta), 0.0_DFP, 1.0_DFP - zeta, -zeta, &
                  0.0_DFP, zeta]
      dn(:, 3) = [-l1, -xi, -eta, l1, xi, eta]
      jac = MATMUL(x6, dn)
      detJ(ii) = jac(1, 1) * (jac(2, 2) * jac(3, 3) - jac(2, 3) * jac(3, 2))
      detJ(ii) = detJ(ii) &
                 - jac(1, 2) * (jac(2, 1) * jac(3, 3) - jac(2, 3) * jac(3, 1))
      detJ(ii) = detJ(ii) &
                 + jac(1, 3) * (jac(2, 1) * jac(3, 2) - jac(2, 2) * jac(3, 1))
      detJ(ii) = ABS(detJ(ii))
    END IF
  END DO
END SUBROUTINE MapUnitPrism

!----------------------------------------------------------------------------
!                                                       UnitLineQuadrature
!----------------------------------------------------------------------------

!> Quadrature points and weights on the interval [0, 1].
!
! Row 1 of `ans` holds the points and row 2 the weights.

SUBROUTINE UnitLineQuadrature(nips, quadType, ans, alpha, beta, lambda)
  INTEGER(I4B), INTENT(IN) :: nips(1)
  !! number of points
  INTEGER(I4B), INTENT(IN) :: quadType
  !! quadrature type
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points and weights, 2 by `nips(1)`
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
  !! Jacobi and ultraspherical parameters

  REAL(DFP) :: segment(1, 2)
  INTEGER(I4B) :: nrow, ncol

  segment(1, :) = [0.0_DFP, 1.0_DFP]
  CALL QuadraturePoint_Line_(nips=nips, quadType=quadType, &
                             layout="INCREASING", xij=segment, &
                             alpha=alpha, beta=beta, lambda=lambda, &
                             ans=ans, nrow=nrow, ncol=ncol)
END SUBROUTINE UnitLineQuadrature

!----------------------------------------------------------------------------
!                                                         TensorQuadrature
!----------------------------------------------------------------------------

!> Product of a triangle rule and a line rule on the unit prism.
!
! `tri` holds the points (rows 1 and 2) and weights (row 3) on the unit
! triangle. `lin` holds the points (row 1) and weights (row 2) on [0, 1].
! The result is mapped to `xij` if present, otherwise to the reference
! prism `refPrism`. The weights include the jacobian of this map.

SUBROUTINE TensorQuadrature(tri, lin, refPrism, ans, nrow, ncol, xij)
  REAL(DFP), INTENT(IN) :: tri(:, :)
  !! triangle rule on the unit triangle
  REAL(DFP), INTENT(IN) :: lin(:, :)
  !! line rule on [0, 1]
  CHARACTER(*), INTENT(IN) :: refPrism
  !! `"UNIT"` or `"BIUNIT"`; not used if `xij` is present
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points (rows 1 to nsd) and weights (last row)
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism

  REAL(DFP), ALLOCATABLE :: xin(:, :), detJ(:)
  REAL(DFP) :: biunit(3, 6)
  INTEGER(I4B) :: nt, nl, ii, jj, kk, nsd

  nt = SIZE(tri, 2)
  nl = SIZE(lin, 2)
  nrow = QuadratureRows(xij=xij)
  ncol = nt * nl
  nsd = nrow - 1

  ALLOCATE (xin(3, ncol), detJ(ncol))
  kk = 0
  DO jj = 1, nl
    DO ii = 1, nt
      kk = kk + 1
      xin(1:2, kk) = tri(1:2, ii)
      xin(3, kk) = lin(1, jj)
    END DO
  END DO

  IF (PRESENT(xij)) THEN
    CALL MapUnitPrism(xin=xin, ans=ans, nrow=nsd, xij=xij, detJ=detJ)
  ELSE IF (RefName(refPrism) .EQ. "BIUNIT") THEN
    biunit = RefCoord_Prism("BIUNIT")
    CALL MapUnitPrism(xin=xin, ans=ans, nrow=nsd, xij=biunit, detJ=detJ)
  ELSE
    CALL MapUnitPrism(xin=xin, ans=ans, nrow=nsd, detJ=detJ)
  END IF

  kk = 0
  DO jj = 1, nl
    DO ii = 1, nt
      kk = kk + 1
      ans(nrow, kk) = tri(3, ii) * lin(2, jj) * detJ(kk)
    END DO
  END DO
END SUBROUTINE TensorQuadrature

!----------------------------------------------------------------------------
!                                                     TriangleLineQuadrature
!----------------------------------------------------------------------------

!> Rule of a prism from the order of the triangle rule and the number of
! points of the line rule. The arguments are those of
! QuadraturePoint_Prism3_ and QuadraturePoint_Prism4_.

SUBROUTINE TriangleLineQuadrature(orderxy, nipsz, quadType1, quadType2, &
                                  refPrism, ans, nrow, ncol, xij, alpha, &
                                  beta, lambda)
  INTEGER(I4B), INTENT(IN) :: orderxy
  !! order of the triangle rule
  INTEGER(I4B), INTENT(IN) :: nipsz(1)
  !! number of points of the line rule
  INTEGER(I4B), INTENT(IN) :: quadType1, quadType2
  !! quadrature types of the triangle rule and of the line rule
  CHARACTER(*), INTENT(IN) :: refPrism
  !! `"UNIT"` or `"BIUNIT"`; not used if `xij` is present
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! points and weights
  INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  !! number of rows and columns written in `ans`
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism
  REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
  !! Jacobi and ultraspherical parameters of the line rule

  REAL(DFP), ALLOCATABLE :: tri(:, :), lin(:, :)
  INTEGER(I4B) :: tnips

  tnips = QuadratureNumber_Triangle(order=orderxy, quadType=quadType1)
  ALLOCATE (tri(3, tnips), lin(2, nipsz(1)))

  CALL QuadraturePoint_Triangle_(order=orderxy, quadType=quadType1, &
                                 refTriangle="UNIT", ans=tri, nrow=nrow, &
                                 ncol=ncol)
  CALL UnitLineQuadrature(nips=nipsz, quadType=quadType2, ans=lin, &
                          alpha=alpha, beta=beta, lambda=lambda)
  CALL TensorQuadrature(tri=tri, lin=lin, refPrism=refPrism, ans=ans, &
                        nrow=nrow, ncol=ncol, xij=xij)
END SUBROUTINE TriangleLineQuadrature

!----------------------------------------------------------------------------
!                                                             QuadratureRows
!----------------------------------------------------------------------------

!> Number of rows of a quadrature array: the coordinates and the weight.

PURE FUNCTION QuadratureRows(xij) RESULT(ans)
  REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! vertices of the prism
  INTEGER(I4B) :: ans
  !! `SIZE(xij, 1) + 1`, or 4 if `xij` is absent

  ans = 4
  IF (PRESENT(xij)) ans = SIZE(xij, 1) + 1
END FUNCTION QuadratureRows

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

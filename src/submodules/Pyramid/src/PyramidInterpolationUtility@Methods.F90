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
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle_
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
! ISSUE: #165 Implement LagrangeDegree_Pyramid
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
SELECT CASE (ipType)
CASE (Equidistance)
  CALL EquidistancePoint_Pyramid_(order=order, ans=ans, nrow=nrow, &
                                  ncol=ncol, xij=xij)
CASE DEFAULT
  ! FIX: only equidistant points are implemented
  CALL NotImplementedMsg(routine="InterpolationPoint_Pyramid_()")
  nrow = 0
  ncol = 0
END SELECT
END PROCEDURE InterpolationPoint_Pyramid_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid1
INTEGER(I4B) :: tsize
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

CALL LagrangeCoeff_Pyramid4_(order=order, xij=xij, basisType=basisType, &
               refPyramid=refPyramid, alpha=alpha, beta=beta, lambda=lambda, &
                             ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE LagrangeCoeff_Pyramid4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Pyramid1_
REAL(DFP), DIMENSION(SIZE(xij, 2), SIZE(xij, 2)) :: V
INTEGER(I4B), DIMENSION(SIZE(xij, 2)) :: ipiv
INTEGER(I4B) :: info, nrow, ncol

tsize = SIZE(xij, 2)

ipiv = 0_I4B; ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP

CALL LagrangeVandermonde_(order=order, xij=xij, elemType=Pyramid, &
                          ans=V, nrow=nrow, ncol=ncol)

CALL GetLU(A=V, IPIV=ipiv, info=info)

CALL LUSolve(A=V, B=ans(1:tsize), IPIV=ipiv, info=info)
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
CALL LagrangeVandermonde_(order=order, xij=xij, ans=ans, nrow=nrow, &
                          ncol=ncol, elemType=Pyramid)
CALL GetInvMat(ans(1:nrow, 1:ncol))
END PROCEDURE LagrangeCoeff_Pyramid4_

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid1
!FIX: QuadraturePoint_Pyramid1
CALL NotImplementedMsg(routine="QuadraturePoint_Pyramid1()")
ALLOCATE (ans(4, 0))
END PROCEDURE QuadraturePoint_Pyramid1

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Pyramid2
!FIX: QuadraturePoint_Pyramid2
CALL NotImplementedMsg(routine="QuadraturePoint_Pyramid2()")
ALLOCATE (ans(4, 0))
END PROCEDURE QuadraturePoint_Pyramid2

!----------------------------------------------------------------------------
!                                             TensorQuadraturePoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Pyramid1
!FIX: TensorQuadraturePoint_Pyramid1
CALL NotImplementedMsg(routine="TensorQuadraturePoint_Pyramid1()")
ALLOCATE (ans(4, 0))
END PROCEDURE TensorQuadraturePoint_Pyramid1

!----------------------------------------------------------------------------
!                                             TensorQuadraturePoint_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Pyramid2
!FIX: TensorQuadraturePoint_Pyramid2
CALL NotImplementedMsg(routine="TensorQuadraturePoint_Pyramid2()")
ALLOCATE (ans(4, 0))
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
!FIX: LagrangeEvalAll_Pyramid1
CALL NotImplementedMsg(routine="LagrangeEvalAll_Pyramid1_()")
tsize = 0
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
!FIX: LagrangeEvalAll_Pyramid2
CALL NotImplementedMsg(routine="LagrangeEvalAll_Pyramid2_()")
nrow = 0
ncol = 0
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
!FIX: Implement LagrangeGradientEvalAll_Pyramid1_
CALL NotImplementedMsg(routine="LagrangeGradientEvalAll_Pyramid1_()")
dim1 = 0
dim2 = 0
dim3 = 0
END PROCEDURE LagrangeGradientEvalAll_Pyramid1_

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
!                                                          NotImplementedMsg
!----------------------------------------------------------------------------

!> Prints an error to `stderr`: the routine is not implemented yet.

SUBROUTINE NotImplementedMsg(routine)
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  CALL ErrorMsg(msg="This routine is not implemented for pyramid elements", &
                routine=routine, unitno=stderr, line=__LINE__, &
                file=__FILE__)
END SUBROUTINE NotImplementedMsg

END SUBMODULE Methods

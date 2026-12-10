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
USE ErrorHandling, ONLY: ErrorMsg
USE GE_CompRoutineMethods, ONLY: GetInvMat
USE GE_LUMethods, ONLY: GetLU
USE GE_LUMethods, ONLY: LUSolve
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: Triangle3
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde_
USE ReferencePrism_Method, ONLY: GetEdgeConnectivity_Prism
IMPLICIT NONE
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
!FIX: Implement RefElemDomain_Prism
CALL NotImplementedMsg(routine="RefElemDomain_Prism()")
ans = ""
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
ncol = LagrangeDOF_Prism(order=order)
ALLOCATE (ans(nrow, ncol))
CALL EquidistancePoint_Prism_(order=order, ans=ans, nrow=nrow, ncol=ncol, &
                              xij=xij)
END PROCEDURE EquidistancePoint_Prism

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistancePoint_Prism_
! nodecoord( :, 1 ) = [0,0,-1]
! nodecoord( :, 2 ) = [1,0,-1]
! nodecoord( :, 3 ) = [0,1,-1]
! nodecoord( :, 4 ) = [0,0,1]
! nodecoord( :, 5 ) = [1,0,1]
! nodecoord( :, 6 ) = [0,1,1]
!ISSUE: #160 Implement EquidistancePoint_Prism routine
nrow = 3
ncol = LagrangeDOF_Prism(order=order)
END PROCEDURE EquidistancePoint_Prism_

!----------------------------------------------------------------------------
!                                            EquidistanceInPoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE EquidistanceInPoint_Prism
!FIX: Implement EquidistanceInPoint_Prism routine
ALLOCATE (ans(3, 0))
END PROCEDURE EquidistanceInPoint_Prism

!----------------------------------------------------------------------------
!                                                  InterpolationPoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Prism
SELECT CASE (ipType)
CASE (Equidistance)
  nodecoord = EquidistancePoint_Prism(xij=xij, order=order)
CASE DEFAULT
  !FIX: Implement the other types of interpolation points
  CALL NotImplementedMsg(routine="InterpolationPoint_Prism()")
  ALLOCATE (nodecoord(3, 0))
END SELECT
END PROCEDURE InterpolationPoint_Prism

!----------------------------------------------------------------------------
!                                                  InterpolationPoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE InterpolationPoint_Prism_
!FIX: Implement InterpolationPoint_Prism_
CALL NotImplementedMsg(routine="InterpolationPoint_Prism_()")
nrow = 0
ncol = 0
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
!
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
!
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
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism3_
INTEGER(I4B) :: info

tsize = SIZE(v, 1)

ans(1:tsize) = 0.0_DFP; ans(i) = 1.0_DFP
CALL LUSolve(A=v, B=ans(1:tsize), IPIV=ipiv, info=info)
END PROCEDURE LagrangeCoeff_Prism3_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeCoeff_Prism4_
INTEGER(I4B), ALLOCATABLE :: degree(:, :)

degree = LagrangeDegree_Prism(order=order)
CALL LagrangeVandermonde_(xij=xij, degree=degree, ans=ans, nrow=nrow, &
                          ncol=ncol)
CALL GetInvMat(ans(1:nrow, 1:ncol))
END PROCEDURE LagrangeCoeff_Prism4_

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism1
! FIX: Implement QuadraturePoint_Prism1
CALL NotImplementedMsg(routine="QuadraturePoint_Prism1()")
ALLOCATE (ans(4, 0))
END PROCEDURE QuadraturePoint_Prism1

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Prism2
! FIX: Implement QuadraturePoint_Prism2
CALL NotImplementedMsg(routine="QuadraturePoint_Prism2()")
ALLOCATE (ans(4, 0))
END PROCEDURE QuadraturePoint_Prism2

!----------------------------------------------------------------------------
!                                             TensorQuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Prism1
!FIX: Implement TensorQuadraturePoint_Prism1
CALL NotImplementedMsg(routine="TensorQuadraturePoint_Prism1()")
ALLOCATE (ans(4, 0))
END PROCEDURE TensorQuadraturePoint_Prism1

!----------------------------------------------------------------------------
!                                             TensorQuadraturePoint_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Prism2
!FIX: Implement TensorQuadraturePoint_Prism2
CALL NotImplementedMsg(routine="TensorQuadraturePoint_Prism2()")
ALLOCATE (ans(4, 0))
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
!                                             LagrangeEvalAll_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Prism1_
! FIX: Implement LagrangeEvalAll_Prism1
CALL NotImplementedMsg(routine="LagrangeEvalAll_Prism1_()")
tsize = 0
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
!
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeEvalAll_Prism2_
! FIX: Implement LagrangeEvalAll_Prism2
CALL NotImplementedMsg(routine="LagrangeEvalAll_Prism2_()")
nrow = 0
ncol = 0
END PROCEDURE LagrangeEvalAll_Prism2_

!----------------------------------------------------------------------------
!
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
!                                             LagrangeGradientEvalAll_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE LagrangeGradientEvalAll_Prism1_
!FIX: Implement LagrangeGradientEvalAll_Prism1_
CALL NotImplementedMsg(routine="LagrangeGradientEvalAll_Prism1_()")
dim1 = 0
dim2 = 0
dim3 = 0
END PROCEDURE LagrangeGradientEvalAll_Prism1_

!----------------------------------------------------------------------------
!                                                          NotImplementedMsg
!----------------------------------------------------------------------------

!> Prints an error to `stderr`: the routine is not implemented yet.

SUBROUTINE NotImplementedMsg(routine)
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  CALL ErrorMsg(msg="This routine is not implemented for prism elements", &
                routine=routine, unitno=stderr, line=__LINE__, &
                file=__FILE__)
END SUBROUTINE NotImplementedMsg

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

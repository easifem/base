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

SUBMODULE(DiffusionIPGMatrix_Method) Methods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE FEVariable_Method, ONLY: FEVariableGetInterpolation_ => GetInterpolation_
USE MassMatrix_Method, ONLY: MassMatrix_
USE ProductUtility, ONLY: OuterProd_
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_1
CALL DiffusionIPGMatrix1_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, ansCoeff=math%zero, &
  scale=math%one, addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix1_1

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_2
CALL DiffusionIPGMatrix1_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, tau=tau, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no, ans=ans, &
  nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix1_2

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_3
CALL DiffusionIPGMatrix1_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, masterTau=masterTau, &
  masterTauRank=masterTauRank, slaveTau=slaveTau, &
  slaveTauRank=slaveTauRank, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix1_3

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_4
CALL DiffusionIPGMatrix1_( &
  masterTest=obj%master%elemsd, slaveTest=obj%slave%elemsd, &
  masterTrial=obj%master%elemsd, slaveTrial=obj%slave%elemsd, &
  facetElemsd=obj%master%facetElemsd, tau=tau, ansCoeff=math%zero, &
  scale=math%one, addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix1_4

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_5
INTEGER(I4B) :: i1, i2, j1, j2

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

i1 = 0
j1 = 0

! masterTest-masterTrial
CALL MassMatrix_(N=masterTest%N, M=masterTrial%N, js=facetElemsd%js, &
                 ws=facetElemsd%ws, thickness=facetElemsd%thickness, &
                 nips=facetElemsd%nips, nns1=masterTest%nns, &
                 nns2=masterTrial%nns, ans=ans(i1 + 1:, j1 + 1:), &
                 nrow=i2, ncol=j2, ansCoeff=math%one, scale=scale)

j1 = j1 + j2

! masterTest-slaveTrial
CALL MassMatrix_(N=masterTest%N, M=slaveTrial%N, js=facetElemsd%js, &
                 ws=facetElemsd%ws, thickness=facetElemsd%thickness, &
                 nips=facetElemsd%nips, nns1=masterTest%nns, &
                 nns2=slaveTrial%nns, ans=ans(i1 + 1:, j1 + 1:), &
                 nrow=i2, ncol=j2, ansCoeff=math%one, scale=-scale)

i1 = i1 + i2
j1 = 0

! slaveTest-masterTrial
CALL MassMatrix_(N=slaveTest%N, M=masterTrial%N, js=facetElemsd%js, &
                 ws=facetElemsd%ws, thickness=facetElemsd%thickness, &
                 nips=facetElemsd%nips, nns1=slaveTest%nns, &
                 nns2=masterTrial%nns, ans=ans(i1 + 1:, j1 + 1:), &
                 nrow=i2, ncol=j2, ansCoeff=math%one, scale=-scale)

j1 = j1 + j2
! slaveTest-slaveTrial
CALL MassMatrix_(N=slaveTest%N, M=slaveTrial%N, js=facetElemsd%js, &
                 ws=facetElemsd%ws, thickness=facetElemsd%thickness, &
                 nips=facetElemsd%nips, nns1=slaveTest%nns, &
                 nns2=slaveTrial%nns, ans=ans(i1 + 1:, j1 + 1:), &
                 nrow=i2, ncol=j2, ansCoeff=math%one, scale=scale)

END PROCEDURE DiffusionIPGMatrix1_5

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_6
INTEGER(I4B) :: ips
REAL(DFP) :: realval

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  realval = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
            facetElemsd%thickness(ips) * tau(ips)

  CALL JumpJumpAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterScale=realval, &
    slaveScale=realval, ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix1_6

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_7
INTEGER(I4B) :: ips
REAL(DFP) :: realval, masterTaubar, slaveTaubar, T(0)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  CALL FEVariableGetInterpolation_( &
    obj=masterTau, RANK=masterTauRank, N=masterTest%N, &
    nns=masterTest%nns, spaceIndx=ips, timeIndx=math%one_i, T=T, &
    nnt=math%zero_i, scale=math%one, addContribution=math%no, &
    ans=masterTaubar)

  CALL FEVariableGetInterpolation_( &
    obj=slaveTau, RANK=slaveTauRank, N=slaveTest%N, nns=slaveTest%nns, &
    spaceIndx=ips, timeIndx=math%one_i, T=T, nnt=math%zero_i, &
    scale=math%one, addContribution=math%no, ans=slaveTaubar)

  realval = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
            facetElemsd%thickness(ips)

  CALL JumpJumpAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterScale=realval * masterTaubar, &
    slaveScale=realval * slaveTaubar, ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix1_7

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix1_8
CALL DiffusionIPGMatrix1_( &
  masterTest=obj%master%elemsd, slaveTest=obj%slave%elemsd, &
  masterTrial=obj%master%elemsd, slaveTrial=obj%slave%elemsd, &
  facetElemsd=obj%master%facetElemsd, tau=tau, ansCoeff=ansCoeff, &
  scale=scale, addContribution=addContribution, ans=ans, nrow=nrow, &
  ncol=ncol)
END PROCEDURE DiffusionIPGMatrix1_8

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_1
CALL DiffusionIPGMatrix2_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, ansCoeff=math%zero, &
  scale=math%one, addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_1

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_2
CALL DiffusionIPGMatrix2_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, tau=tau, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no, ans=ans, &
  nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_2

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_3
CALL DiffusionIPGMatrix2_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, masterTau=masterTau, &
  masterTauRank=masterTauRank, slaveTau=slaveTau, &
  slaveTauRank=slaveTauRank, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_3

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_4
CALL DiffusionIPGMatrix2_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, masterTau=masterTau, &
  masterTauRank=masterTauRank, slaveTau=slaveTau, &
  slaveTauRank=slaveTauRank, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_4

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_5
CALL DiffusionIPGMatrix2_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, masterTau=masterTau, &
  slaveTau=slaveTau, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_5

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_6
CALL DiffusionIPGMatrix2_( &
  masterTest=obj%master%elemsd, slaveTest=obj%slave%elemsd, &
  masterTrial=obj%master%elemsd, slaveTrial=obj%slave%elemsd, &
  facetElemsd=obj%master%facetElemsd, masterTau=masterTau, &
  slaveTau=slaveTau, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_6

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_7
CALL DiffusionIPGMatrix2_( &
  masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
  slaveTrial=slaveTrial, facetElemsd=facetElemsd, masterTau=masterTau, &
  slaveTau=slaveTau, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_7

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_8
INTEGER(I4B) :: ips, nsd
REAL(DFP) :: realval, vec(3)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF
nsd = facetElemsd%nsd

DO ips = 1, facetElemsd%nips
  realval = scale * math%half * facetElemsd%js(ips) * &
            facetElemsd%ws(ips) * facetElemsd%thickness(ips)

  vec(1:nsd) = realval * facetElemsd%normal(1:nsd, ips)

  CALL JumpAverageAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterVec=vec(1:nsd), &
    slaveVec=vec(1:nsd), ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix2_8

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_9
INTEGER(I4B) :: ips, nsd
REAL(DFP) :: realval, vec(3)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF
nsd = facetElemsd%nsd

DO ips = 1, facetElemsd%nips
  realval = scale * math%half * facetElemsd%js(ips) * &
            facetElemsd%ws(ips) * facetElemsd%thickness(ips) * tau(ips)

  vec(1:nsd) = realval * facetElemsd%normal(1:nsd, ips)

  CALL JumpAverageAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterVec=vec(1:nsd), &
    slaveVec=vec(1:nsd), ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix2_9

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_10
INTEGER(I4B) :: ips, nsd
REAL(DFP) :: realval, masterTaubar, slaveTaubar, T(0), masterVec(3), &
             slaveVec(3)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF
nsd = facetElemsd%nsd

DO ips = 1, facetElemsd%nips
  CALL FEVariableGetInterpolation_( &
    obj=masterTau, RANK=masterTauRank, N=masterTest%N, &
    nns=masterTest%nns, spaceIndx=ips, timeIndx=math%one_i, T=T, &
    nnt=math%zero_i, scale=math%one, addContribution=math%no, &
    ans=masterTaubar)

  CALL FEVariableGetInterpolation_( &
    obj=slaveTau, RANK=slaveTauRank, N=slaveTest%N, nns=slaveTest%nns, &
    spaceIndx=ips, timeIndx=math%one_i, T=T, nnt=math%zero_i, &
    scale=math%one, addContribution=math%no, ans=slaveTaubar)

  realval = scale * math%half * facetElemsd%js(ips) * &
            facetElemsd%ws(ips) * facetElemsd%thickness(ips)

  masterVec(1:nsd) = (realval * masterTaubar) &
                     *facetElemsd%normal(1:nsd, ips)
  slaveVec(1:nsd) = (realval * slaveTaubar) &
                    *facetElemsd%normal(1:nsd, ips)

  CALL JumpAverageAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterVec=masterVec(1:nsd), &
    slaveVec=slaveVec(1:nsd), ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix2_10

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_11
INTEGER(I4B) :: ips, ii, jj, kk, nsd1, nsd2
REAL(DFP) :: realval, T(0), masterVec(3), slaveVec(3), &
             taubar(fevaropt%defaultMatrixSize, fevaropt%defaultMatrixSize)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  realval = scale * math%half * facetElemsd%js(ips) * &
            facetElemsd%ws(ips) * facetElemsd%thickness(ips)

  ! n_i tau_ij d/dx_j: the vector is (tau^T n)_j
  CALL FEVariableGetInterpolation_( &
    obj=masterTau, RANK=masterTauRank, N=masterTest%N, &
    nns=masterTest%nns, spaceIndx=ips, timeIndx=math%one_i, T=T, &
    nnt=math%zero_i, scale=realval, addContribution=math%no, &
    ans=taubar, nrow=ii, ncol=jj)

  nsd1 = jj
  DO kk = 1, nsd1
    masterVec(kk) = DOT_PRODUCT(facetElemsd%normal(1:ii, ips), &
                                taubar(1:ii, kk))
  END DO

  CALL FEVariableGetInterpolation_( &
    obj=slaveTau, RANK=slaveTauRank, N=slaveTest%N, nns=slaveTest%nns, &
    spaceIndx=ips, timeIndx=math%one_i, T=T, nnt=math%zero_i, &
    scale=realval, addContribution=math%no, ans=taubar, nrow=ii, &
    ncol=jj)

  nsd2 = jj
  DO kk = 1, nsd2
    slaveVec(kk) = DOT_PRODUCT(facetElemsd%normal(1:ii, ips), &
                               taubar(1:ii, kk))
  END DO

  CALL JumpAverageAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterVec=masterVec(1:nsd1), &
    slaveVec=slaveVec(1:nsd2), ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix2_11

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_12
INTEGER(I4B) :: ips, nsd
REAL(DFP) :: realval, masterVec(3), slaveVec(3)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF
nsd = facetElemsd%nsd

DO ips = 1, facetElemsd%nips
  realval = scale * math%half * facetElemsd%js(ips) * &
            facetElemsd%ws(ips) * facetElemsd%thickness(ips)

  masterVec(1:nsd) = (realval * masterTau(ips)) &
                     *facetElemsd%normal(1:nsd, ips)
  slaveVec(1:nsd) = (realval * slaveTau(ips)) &
                    *facetElemsd%normal(1:nsd, ips)

  CALL JumpAverageAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterVec=masterVec(1:nsd), &
    slaveVec=slaveVec(1:nsd), ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix2_12

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_13
CALL DiffusionIPGMatrix2_( &
  masterTest=obj%master%elemsd, slaveTest=obj%slave%elemsd, &
  masterTrial=obj%master%elemsd, slaveTrial=obj%slave%elemsd, &
  facetElemsd=obj%master%facetElemsd, masterTau=masterTau, &
  slaveTau=slaveTau, ansCoeff=ansCoeff, scale=scale, &
  addContribution=addContribution, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE DiffusionIPGMatrix2_13

!----------------------------------------------------------------------------
!                                                        DiffusionIPGMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionIPGMatrix2_14
INTEGER(I4B) :: ips, nsd
REAL(DFP) :: realval, masterVec(3), slaveVec(3)

nrow = masterTest%nns + slaveTest%nns
ncol = masterTrial%nns + slaveTrial%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF
nsd = facetElemsd%nsd

DO ips = 1, facetElemsd%nips
  realval = scale * math%half * facetElemsd%js(ips) * &
            facetElemsd%ws(ips) * facetElemsd%thickness(ips)

  masterVec(1:nsd) = (realval * masterTau) * facetElemsd%normal(1:nsd, ips)

  slaveVec(1:nsd) = (realval * slaveTau) * facetElemsd%normal(1:nsd, ips)

  CALL JumpAverageAtPoint( &
    masterTest=masterTest, slaveTest=slaveTest, masterTrial=masterTrial, &
    slaveTrial=slaveTrial, ips=ips, masterVec=masterVec(1:nsd), &
    slaveVec=slaveVec(1:nsd), ans=ans)
END DO
END PROCEDURE DiffusionIPGMatrix2_14

!----------------------------------------------------------------------------
!                                                            JumpJumpAtPoint
!----------------------------------------------------------------------------

! Adds the jump-jump term of one quadrature point to `ans`.
! The columns of the master trial functions are scaled by `masterScale`.
! The columns of the slave trial functions are scaled by `slaveScale`.
! The two off-diagonal blocks get a minus sign.

PURE SUBROUTINE JumpJumpAtPoint( &
  masterTest, slaveTest, masterTrial, slaveTrial, ips, masterScale, &
  slaveScale, ans)
  TYPE(ElemShapeData_), INTENT(IN) :: masterTest
  !! master test function
  TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
  !! slave test function
  TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
  !! master trial function
  TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
  !! slave trial function
  INTEGER(I4B), INTENT(IN) :: ips
  !! quadrature point of the face
  REAL(DFP), INTENT(IN) :: masterScale
  !! weight of the columns of the master trial functions
  REAL(DFP), INTENT(IN) :: slaveScale
  !! weight of the columns of the slave trial functions
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! facet matrix, the contribution is added to it

  INTEGER(I4B) :: nm1, nm2, ns1, ns2, ii, jj

  nm1 = masterTest%nns
  ns1 = slaveTest%nns
  nm2 = masterTrial%nns
  ns2 = slaveTrial%nns

  ! masterTest-masterTrial
  CALL OuterProd_( &
    a=masterTest%N(1:nm1, ips), b=masterTrial%N(1:nm2, ips), &
    anscoeff=math%one, scale=masterScale, ans=ans(1:, 1:), nrow=ii, &
    ncol=jj)

  ! masterTest-slaveTrial
  CALL OuterProd_( &
    a=masterTest%N(1:nm1, ips), b=slaveTrial%N(1:ns2, ips), &
    anscoeff=math%one, scale=-slaveScale, ans=ans(1:, nm2 + 1:), &
    nrow=ii, ncol=jj)

  ! slaveTest-masterTrial
  CALL OuterProd_( &
    a=slaveTest%N(1:ns1, ips), b=masterTrial%N(1:nm2, ips), &
    anscoeff=math%one, scale=-masterScale, ans=ans(nm1 + 1:, 1:), &
    nrow=ii, ncol=jj)

  ! slaveTest-slaveTrial
  CALL OuterProd_( &
    a=slaveTest%N(1:ns1, ips), b=slaveTrial%N(1:ns2, ips), &
    anscoeff=math%one, scale=slaveScale, ans=ans(nm1 + 1:, nm2 + 1:), &
    nrow=ii, ncol=jj)
END SUBROUTINE JumpJumpAtPoint

!----------------------------------------------------------------------------
!                                                         JumpAverageAtPoint
!----------------------------------------------------------------------------

! Adds the jump-average term of one quadrature point to `ans`.
! The flux of a master trial function is `masterVec . grad N_J`.
! The flux of a slave trial function is `slaveVec . grad N_J`.
! Each vector already holds the weight, the 1/2 of the average, `tau`
! and the normal.
! The master test rows get the flux, the slave test rows get minus it.
! The routine works column by column and needs no work array.

PURE SUBROUTINE JumpAverageAtPoint( &
  masterTest, slaveTest, masterTrial, slaveTrial, ips, masterVec, &
  slaveVec, ans)
  TYPE(ElemShapeData_), INTENT(IN) :: masterTest
  !! master test function
  TYPE(ElemShapeData_), INTENT(IN) :: slaveTest
  !! slave test function
  TYPE(ElemShapeData_), INTENT(IN) :: masterTrial
  !! master trial function, `dNdXt` at the points of the face
  TYPE(ElemShapeData_), INTENT(IN) :: slaveTrial
  !! slave trial function, `dNdXt` at the points of the face
  INTEGER(I4B), INTENT(IN) :: ips
  !! quadrature point of the face
  REAL(DFP), INTENT(IN) :: masterVec(:)
  !! vector for the gradient of the master trial functions, size nsd
  REAL(DFP), INTENT(IN) :: slaveVec(:)
  !! vector for the gradient of the slave trial functions, size nsd
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! facet matrix, the contribution is added to it

  INTEGER(I4B) :: nm1, ns1, nm2, ns2, r1, r2, jj, kk, col
  REAL(DFP) :: flux

  nm1 = masterTest%nns
  ns1 = slaveTest%nns
  nm2 = masterTrial%nns
  ns2 = slaveTrial%nns
  r1 = nm1 + 1
  r2 = nm1 + ns1

  ! Columns of the master trial functions
  DO jj = 1, nm2
    flux = math%zero
    DO kk = 1, SIZE(masterVec)
      flux = flux + masterTrial%dNdXt(jj, kk, ips) * masterVec(kk)
    END DO

    ans(1:nm1, jj) = ans(1:nm1, jj) + flux * masterTest%N(1:nm1, ips)
    ans(r1:r2, jj) = ans(r1:r2, jj) - flux * slaveTest%N(1:ns1, ips)
  END DO

  ! Columns of the slave trial functions
  DO jj = 1, ns2
    flux = math%zero
    DO kk = 1, SIZE(slaveVec)
      flux = flux + slaveTrial%dNdXt(jj, kk, ips) * slaveVec(kk)
    END DO

    col = nm2 + jj
    ans(1:nm1, col) = ans(1:nm1, col) + flux * masterTest%N(1:nm1, ips)
    ans(r1:r2, col) = ans(r1:r2, col) - flux * slaveTest%N(1:ns1, ips)
  END DO
END SUBROUTINE JumpAverageAtPoint

END SUBMODULE Methods

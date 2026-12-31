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
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-29
! summary: Nitsche matrices of a face for diffusion problems

SUBMODULE(DiffusionNitscheMatrix_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                  DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_1
CALL DiffusionNitscheMatrix1_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix1_1

!----------------------------------------------------------------------------
!                                                  DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_2
CALL DiffusionNitscheMatrix1_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix1_2

!----------------------------------------------------------------------------
!                                                     DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_3
CALL DiffusionNitscheMatrix1_( &
  testCellElemsd=testCellElemsd, trialCellElemsd=trialCellElemsd, &
  facetElemsd=facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix1_3

!----------------------------------------------------------------------------
!                                                     DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_4
CALL DiffusionNitscheMatrix1_( &
  testCellElemsd=testCellElemsd, trialCellElemsd=trialCellElemsd, &
  facetElemsd=facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix1_4

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_5
CALL DiffusionNitscheMatrix1_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheMatrix1_5

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_6
CALL DiffusionNitscheMatrix1_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheMatrix1_6

!----------------------------------------------------------------------------
!                                                   DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_7
INTEGER(I4B) :: ips, ii, nsd
REAL(DFP) :: areal, areal2

nrow = testCellElemsd%nns
ncol = trialCellElemsd%nns
nsd = trialCellElemsd%nsd

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * k(ips)

  DO ii = 1, ncol
    ! k grad N_b . n at the point, times the weight
    areal2 = areal * DOT_PRODUCT(trialCellElemsd%dNdXt(ii, 1:nsd, ips), &
                                 facetElemsd%normal(1:nsd, ips))
    ans(1:nrow, ii) = ans(1:nrow, ii) + areal2 * testCellElemsd%N(1:nrow, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheMatrix1_7

!----------------------------------------------------------------------------
!                                                   DiffusionNitscheMatrix1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix1_8
INTEGER(I4B) :: ips, ii, nsd
REAL(DFP) :: areal, areal2

nrow = testCellElemsd%nns
ncol = trialCellElemsd%nns
nsd = trialCellElemsd%nsd

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * k

  DO ii = 1, ncol
    ! k grad N_b . n at the point, times the weight
    areal2 = areal * DOT_PRODUCT( &
             trialCellElemsd%dNdXt(ii, 1:nsd, ips), &
             facetElemsd%normal(1:nsd, ips))
    ans(1:nrow, ii) = ans(1:nrow, ii) + areal2 * testCellElemsd%N(1:nrow, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheMatrix1_8

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_1
CALL DiffusionNitscheMatrix2_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix2_1

!----------------------------------------------------------------------------
!                                                  DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_2
CALL DiffusionNitscheMatrix2_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix2_2

!----------------------------------------------------------------------------
!                                                     DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_3
CALL DiffusionNitscheMatrix2_( &
  testCellElemsd=testCellElemsd, trialCellElemsd=trialCellElemsd, &
  facetElemsd=facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix2_3

!----------------------------------------------------------------------------
!                                                     DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_4
CALL DiffusionNitscheMatrix2_( &
  testCellElemsd=testCellElemsd, trialCellElemsd=trialCellElemsd, &
  facetElemsd=facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix2_4

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_5
CALL DiffusionNitscheMatrix2_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheMatrix2_5

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_6
CALL DiffusionNitscheMatrix2_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, k=k, ans=ans, nrow=nrow, ncol=ncol, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheMatrix2_6

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_7
INTEGER(I4B) :: ips, ii, nsd
REAL(DFP) :: areal, areal2

nrow = testCellElemsd%nns
ncol = trialCellElemsd%nns
nsd = testCellElemsd%nsd

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * k(ips)

  DO ii = 1, nrow
    ! k grad N_a . n at the point, times the weight
    areal2 = areal * DOT_PRODUCT(testCellElemsd%dNdXt(ii, 1:nsd, ips), &
                                 facetElemsd%normal(1:nsd, ips))
    ans(ii, 1:ncol) = ans(ii, 1:ncol) &
                      + areal2 * trialCellElemsd%N(1:ncol, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheMatrix2_7

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix2_8
INTEGER(I4B) :: ips, ii, nsd
REAL(DFP) :: areal, areal2

nrow = testCellElemsd%nns
ncol = trialCellElemsd%nns
nsd = testCellElemsd%nsd

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * k

  DO ii = 1, nrow
    ! k grad N_a . n at the point, times the weight
    areal2 = areal * DOT_PRODUCT(testCellElemsd%dNdXt(ii, 1:nsd, ips), &
                                 facetElemsd%normal(1:nsd, ips))
    ans(ii, 1:ncol) = ans(ii, 1:ncol) &
                      + areal2 * trialCellElemsd%N(1:ncol, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheMatrix2_8

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_1
CALL DiffusionNitscheMatrix3_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, alpha=alpha, ans=ans, nrow=nrow, &
  ncol=ncol, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix3_1

!----------------------------------------------------------------------------
!                                                  DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_2
CALL DiffusionNitscheMatrix3_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, alpha=alpha, ans=ans, nrow=nrow, &
  ncol=ncol, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix3_2

!----------------------------------------------------------------------------
!                                                     DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_3
CALL DiffusionNitscheMatrix3_( &
  testCellElemsd=testCellElemsd, trialCellElemsd=trialCellElemsd, &
  facetElemsd=facetElemsd, alpha=alpha, ans=ans, nrow=nrow, &
  ncol=ncol, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix3_3

!----------------------------------------------------------------------------
!                                                     DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_4
CALL DiffusionNitscheMatrix3_( &
  testCellElemsd=testCellElemsd, trialCellElemsd=trialCellElemsd, &
  facetElemsd=facetElemsd, alpha=alpha, ans=ans, nrow=nrow, &
  ncol=ncol, ansCoeff=math%zero, scale=math%one, &
  addContribution=math%no)
END PROCEDURE DiffusionNitscheMatrix3_4

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_5
CALL DiffusionNitscheMatrix3_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, alpha=alpha, ans=ans, nrow=nrow, &
  ncol=ncol, ansCoeff=ansCoeff, scale=scale, &
  addContribution=addContribution)
END PROCEDURE DiffusionNitscheMatrix3_5

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_6
CALL DiffusionNitscheMatrix3_( &
  testCellElemsd=obj%elemsd, trialCellElemsd=obj%elemsd, &
  facetElemsd=obj%facetElemsd, alpha=alpha, ans=ans, nrow=nrow, &
  ncol=ncol, ansCoeff=ansCoeff, scale=scale, &
  addContribution=addContribution)
END PROCEDURE DiffusionNitscheMatrix3_6

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_7
INTEGER(I4B) :: ips, ii
REAL(DFP) :: areal, areal2

nrow = testCellElemsd%nns
ncol = trialCellElemsd%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * alpha(ips)

  DO ii = 1, ncol
    ! alpha N_b at the point, times the weight
    areal2 = areal * trialCellElemsd%N(ii, ips)
    ans(1:nrow, ii) = ans(1:nrow, ii) + areal2 * testCellElemsd%N(1:nrow, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheMatrix3_7

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheMatrix3_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheMatrix3_8
INTEGER(I4B) :: ips, ii
REAL(DFP) :: areal, areal2

nrow = testCellElemsd%nns
ncol = trialCellElemsd%nns

IF (.NOT. addContribution) THEN
  ans(1:nrow, 1:ncol) = math%zero
ELSE
  ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * alpha

  DO ii = 1, ncol
    ! alpha N_b at the point, times the weight
    areal2 = areal * trialCellElemsd%N(ii, ips)
    ans(1:nrow, ii) = ans(1:nrow, ii) + areal2 * testCellElemsd%N(1:nrow, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheMatrix3_8

END SUBMODULE Methods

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
! date: 2026-12-30
! summary: Nitsche vectors of a face for diffusion problems

SUBMODULE(DiffusionNitscheVector_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_1
CALL DiffusionNitscheVector1_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  k=k, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector1_1

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_2
CALL DiffusionNitscheVector1_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  k=k, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector1_2

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_3
CALL DiffusionNitscheVector1_( &
  testCellElemsd=testCellElemsd, facetElemsd=facetElemsd, &
  k=k, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector1_3

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_4
CALL DiffusionNitscheVector1_( &
  testCellElemsd=testCellElemsd, facetElemsd=facetElemsd, &
  k=k, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector1_4

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_5
CALL DiffusionNitscheVector1_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  k=k, g=g, ans=ans, tsize=tsize, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheVector1_5

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_6
CALL DiffusionNitscheVector1_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  k=k, g=g, ans=ans, tsize=tsize, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheVector1_6

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_7
INTEGER(I4B) :: ips, idim
REAL(DFP) :: areal, areal2

tsize = testCellElemsd%nns

IF (.NOT. addContribution) THEN
  ans(1:tsize) = math%zero
ELSE
  ans(1:tsize) = ansCoeff * ans(1:tsize)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * k(ips) * g(ips)

  DO idim = 1, testCellElemsd%nsd
    areal2 = areal * facetElemsd%normal(idim, ips)
    ans(1:tsize) = ans(1:tsize) &
                   + areal2 * testCellElemsd%dNdXt(1:tsize, idim, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheVector1_7

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector1_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector1_8
INTEGER(I4B) :: ips, idim
REAL(DFP) :: areal, areal2

tsize = testCellElemsd%nns

IF (.NOT. addContribution) THEN
  ans(1:tsize) = math%zero
ELSE
  ans(1:tsize) = ansCoeff * ans(1:tsize)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * k * g(ips)

  DO idim = 1, testCellElemsd%nsd
    areal2 = areal * facetElemsd%normal(idim, ips)
    ans(1:tsize) = ans(1:tsize) &
                   + areal2 * testCellElemsd%dNdXt(1:tsize, idim, ips)
  END DO
END DO
END PROCEDURE DiffusionNitscheVector1_8

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_1
CALL DiffusionNitscheVector2_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  alpha=alpha, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector2_1

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_2
CALL DiffusionNitscheVector2_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  alpha=alpha, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector2_2

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_3
CALL DiffusionNitscheVector2_( &
  testCellElemsd=testCellElemsd, facetElemsd=facetElemsd, &
  alpha=alpha, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector2_3

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_4
CALL DiffusionNitscheVector2_( &
  testCellElemsd=testCellElemsd, facetElemsd=facetElemsd, &
  alpha=alpha, g=g, ans=ans, tsize=tsize, &
  ansCoeff=math%zero, scale=math%one, addContribution=math%no)
END PROCEDURE DiffusionNitscheVector2_4

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_5
CALL DiffusionNitscheVector2_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  alpha=alpha, g=g, ans=ans, tsize=tsize, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheVector2_5

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_6
CALL DiffusionNitscheVector2_( &
  testCellElemsd=obj%elemsd, facetElemsd=obj%facetElemsd, &
  alpha=alpha, g=g, ans=ans, tsize=tsize, &
  ansCoeff=ansCoeff, scale=scale, addContribution=addContribution)
END PROCEDURE DiffusionNitscheVector2_6

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_7
INTEGER(I4B) :: ips
REAL(DFP) :: areal

tsize = testCellElemsd%nns

IF (.NOT. addContribution) THEN
  ans(1:tsize) = math%zero
ELSE
  ans(1:tsize) = ansCoeff * ans(1:tsize)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * alpha(ips) * g(ips)

  ans(1:tsize) = ans(1:tsize) + areal * testCellElemsd%N(1:tsize, ips)
END DO
END PROCEDURE DiffusionNitscheVector2_7

!----------------------------------------------------------------------------
!                                                    DiffusionNitscheVector2_
!----------------------------------------------------------------------------

MODULE PROCEDURE DiffusionNitscheVector2_8
INTEGER(I4B) :: ips
REAL(DFP) :: areal

tsize = testCellElemsd%nns

IF (.NOT. addContribution) THEN
  ans(1:tsize) = math%zero
ELSE
  ans(1:tsize) = ansCoeff * ans(1:tsize)
END IF

DO ips = 1, facetElemsd%nips
  areal = scale * facetElemsd%js(ips) * facetElemsd%ws(ips) * &
          facetElemsd%thickness(ips) * alpha * g(ips)

  ans(1:tsize) = ans(1:tsize) + areal * testCellElemsd%N(1:tsize, ips)
END DO
END PROCEDURE DiffusionNitscheVector2_8

END SUBMODULE Methods

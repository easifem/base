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

SUBMODULE(STConvectiveMatrix_Method) STCM_11
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           ConvectiveMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE STCM_11a
  !!
  !! projecton --> trial
  !!
  INTEGER(I4B) :: ips, ipt, a, b, ii
  REAL(DFP), ALLOCATABLE :: m6(:, :, :, :, :, :)
  REAL(DFP), ALLOCATABLE :: rhobar(:, :)
  REAL(DFP), ALLOCATABLE :: realval(:)
  REAL(DFP), ALLOCATABLE :: p(:, :, :)
  !!
  !! main
  !!
  CALL GetInterpolation(obj=trial, val=rho, ans=rhobar)
  !!
  if( opt .eq. 1 ) then
    !!
    CALL Reallocate(m6, &
      & SIZE(test(1)%N, 1), &
      & SIZE(trial(1)%N, 1), &
      & trial(1)%nsd, 1, &
      & SIZE(test(1)%T), &
      & SIZE(trial(1)%T))
    !!
    DO ipt = 1, SIZE(trial)
      !!
      realval = trial(ipt)%js * trial(ipt)%ws * trial(ipt)%thickness * &
        & trial(ipt)%wt * trial(ipt)%jt * rhobar(:, ipt)
      !!
      CALL GetProjectionOfdNTdXt(obj=trial(ipt), ans=p, c=c, &
      crank=TypeFEVariableVector, timeIndx=ipt)
      !!
      DO ips = 1, SIZE(realval)
        DO b = 1, SIZE(m6, 6)
          DO a = 1, SIZE(m6, 5)
            DO ii = 1, SIZE(m6, 3)
              m6(:, :, ii, 1, a, b) = m6(:, :, ii, 1, a, b) &
                & + realval(ips) &
                & * outerprod(&
                & test(ipt)%dNTdXt(:, a, ii, ips), &
                & p(:,b,ips))
            END DO
          END DO
        END DO
      END DO
      !!
    END DO
  else
    !!
    CALL Reallocate(m6, &
      & SIZE(test(1)%N, 1), &
      & SIZE(trial(1)%N, 1), &
      & 1, trial(1)%nsd, &
      & SIZE(test(1)%T), &
      & SIZE(trial(1)%T))
    !!
    DO ipt = 1, SIZE(trial)
      !!
      realval = trial(ipt)%js * trial(ipt)%ws * trial(ipt)%thickness * &
        & trial(ipt)%wt * trial(ipt)%jt * rhobar(:, ipt)
      !!
      CALL GetProjectionOfdNTdXt(obj=trial(ipt), ans=p, c=c, &
      crank=TypeFEVariableVector, timeIndx=ipt)
      !!
      DO ips = 1, SIZE(realval)
        DO b = 1, SIZE(m6, 6)
          DO a = 1, SIZE(m6, 5)
            DO ii = 1, SIZE(m6, 4)
              m6(:, :, 1, ii, a, b) = m6(:, :, 1, ii, a, b) &
                & + realval(ips) &
                & * outerprod(&
                & test(ipt)%dNTdXt(:, a, ii, ips), &
                & p(:,b,ips))
            END DO
          END DO
        END DO
      END DO
      !!
    END DO
  end if
  !!
  CALL Convert(from=m6, to=ans)
  !!
  DEALLOCATE (m6, realval, p, rhobar)
  !!
END PROCEDURE STCM_11a

!----------------------------------------------------------------------------
!                                                           ConvectiveMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE STCM_11b
  !!
  !! projecton-->test
  !!
  INTEGER(I4B) :: ips, ipt, a, b, ii
  REAL(DFP), ALLOCATABLE :: m6(:, :, :, :, :, :)
  REAL(DFP), ALLOCATABLE :: rhobar(:, :)
  REAL(DFP), ALLOCATABLE :: realval(:)
  REAL(DFP), ALLOCATABLE :: p(:, :, :)
  !!
  !! main
  !!
  CALL GetInterpolation(obj=trial, val=rho, ans=rhobar)
  !!
  if( opt .eq. 1 ) then
    CALL Reallocate(m6, &
      & SIZE(test(1)%N, 1), &
      & SIZE(trial(1)%N, 1), &
      & trial(1)%nsd, 1, &
      & SIZE(test(1)%T), &
      & SIZE(trial(1)%T))
    !!
    DO ipt = 1, SIZE(trial)
      !!
      realval = trial(ipt)%js * trial(ipt)%ws * trial(ipt)%thickness * &
        & trial(ipt)%wt * trial(ipt)%jt * rhobar(:, ipt)
      !!
      CALL GetProjectionOfdNTdXt(obj=test(ipt), ans=p, c=c, &
      crank=TypeFEVariableVector, timeIndx=ipt)
      !!
      DO ips = 1, SIZE(realval)
        DO b = 1, SIZE(m6, 6)
          DO a = 1, SIZE(m6, 5)
            DO ii = 1, SIZE(m6, 3)
              m6(:, :, ii, 1, a, b) = m6(:, :, ii, 1, a, b) &
                & + realval(ips) &
                & * outerprod( &
                & p(:,a,ips), &
                & trial(ipt)%dNTdXt(:, b, ii, ips))
            END DO
          END DO
        END DO
      END DO
      !!
    END DO
  else
    CALL Reallocate(m6, &
      & SIZE(test(1)%N, 1), &
      & SIZE(trial(1)%N, 1), &
      & 1, trial(1)%nsd, &
      & SIZE(test(1)%T), &
      & SIZE(trial(1)%T))
    !!
    DO ipt = 1, SIZE(trial)
      !!
      realval = trial(ipt)%js * trial(ipt)%ws * trial(ipt)%thickness * &
        & trial(ipt)%wt * trial(ipt)%jt * rhobar(:, ipt)
      !!
      CALL GetProjectionOfdNTdXt(obj=test(ipt), ans=p,c=c, & 
      crank=TypeFEVariableVector, timeIndx=ipt)
      !!
      DO ips = 1, SIZE(realval)
        DO b = 1, SIZE(m6, 6)
          DO a = 1, SIZE(m6, 5)
            DO ii = 1, SIZE(m6, 4)
              m6(:, :, 1, ii, a, b) = m6(:, :, 1, ii, a, b) &
                & + realval(ips) &
                & * outerprod( &
                & p(:,a,ips), &
                & trial(ipt)%dNTdXt(:, b, ii, ips))
            END DO
          END DO
        END DO
      END DO
      !!
    END DO
  end if
  !!
  CALL Convert(from=m6, to=ans)
  !!
  DEALLOCATE (m6, realval, p, rhobar)
  !!
END PROCEDURE STCM_11b

END SUBMODULE STCM_11

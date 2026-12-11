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

SUBMODULE(FEVariable_VectorInterpolationMethod) Methods
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableTime
USE BaseType, ONLY: TypeFEVariableSpaceTime

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                    MasterGetInterpolation_
!----------------------------------------------------------------------------

PURE SUBROUTINE MasterGetInterpolationFromNodal1_(ans, scale, N, nns, nsd, &
                                                  nips, val, valStart, valEnd)
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  REAL(DFP), INTENT(IN) :: scale
  REAL(DFP), INTENT(IN) :: N(:, :)
  INTEGER(I4B), INTENT(IN) :: nns, nsd, nips
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: valStart
  INTEGER(I4B), INTENT(OUT) :: valEnd

  INTEGER(I4B) :: ips, jj, istart, iend

  DO ips = 1, nips
    DO jj = 1, nns
      istart = (jj - 1) * nsd + 1 + valStart
      iend = jj * nsd + valStart
      ans(1:nsd, ips) = ans(1:nsd, ips) &
                        + scale * N(jj, ips) * val(istart:iend)
    END DO
  END DO

  valEnd = valStart + nns * nsd

END SUBROUTINE MasterGetInterpolationFromNodal1_

!----------------------------------------------------------------------------
!                                                    MasterGetInterpolation_
!----------------------------------------------------------------------------

PURE SUBROUTINE MasterGetInterpolationFromNodal2_(ans, scale, N, nns, nsd, &
                                                nips, val, valStart, valEnd, &
                                                  ansStart, ansEnd)
  REAL(DFP), INTENT(INOUT) :: ans(:)
  REAL(DFP), INTENT(IN) :: scale
  REAL(DFP), INTENT(IN) :: N(:, :)
  INTEGER(I4B), INTENT(IN) :: nns, nsd, nips
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: valStart
  INTEGER(I4B), INTENT(OUT) :: valEnd
  INTEGER(I4B), INTENT(IN) :: ansStart
  INTEGER(I4B), INTENT(OUT) :: ansEnd

  INTEGER(I4B) :: ips, jj, ival, jval, ians, jans

  DO ips = 1, nips
    ians = (ips - 1) * nsd + 1 + ansStart
    jans = ips * nsd + ansStart

    DO jj = 1, nns
      ival = (jj - 1) * nsd + 1 + valStart
      jval = jj * nsd + valStart
      ans(ians:jans) = ans(ians:jans) &
                       + scale * N(jj, ips) * val(ival:jval)
    END DO
  END DO

  valEnd = valStart + nns * nsd
  ansEnd = ansStart + nips * nsd

END SUBROUTINE MasterGetInterpolationFromNodal2_

!----------------------------------------------------------------------------
!                                                    MasterGetInterpolation_
!----------------------------------------------------------------------------

PURE SUBROUTINE MasterGetInterpolationFromNodal3_(ans, scale, N, nns, nsd, &
                                                  spaceIndx, val, valStart, &
                                                  valEnd)
  REAL(DFP), INTENT(INOUT) :: ans(:)
  REAL(DFP), INTENT(IN) :: scale
  REAL(DFP), INTENT(IN) :: N(:, :)
  INTEGER(I4B), INTENT(IN) :: nns, nsd, spaceIndx
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: valStart
  INTEGER(I4B), INTENT(OUT) :: valEnd

  INTEGER(I4B) :: jj, istart, iend

  DO jj = 1, nns
    istart = (jj - 1) * nsd + 1 + valStart
    iend = jj * nsd + valStart
    ans(1:nsd) = ans(1:nsd) &
                 + scale * N(jj, spaceIndx) * val(istart:iend)
  END DO

  valEnd = valStart + nns * nsd

END SUBROUTINE MasterGetInterpolationFromNodal3_

!----------------------------------------------------------------------------
!                                                    MasterGetInterpolation_
!----------------------------------------------------------------------------

PURE SUBROUTINE MasterGetInterpolationFromQuadrature1_(ans, scale, nsd, &
                                                       nips, val, valStart, &
                                                       valEnd)
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  REAL(DFP), INTENT(IN) :: scale
  INTEGER(I4B), INTENT(IN) :: nsd, nips
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: valStart
  INTEGER(I4B), INTENT(OUT) :: valEnd

  INTEGER(I4B) :: ips, istart, iend

  DO ips = 1, nips
    istart = (ips - 1) * nsd + 1 + valStart
    iend = ips * nsd + valStart
    ans(1:nsd, ips) = ans(1:nsd, ips) + scale * val(istart:iend)
  END DO

  valEnd = valStart + nips * nsd

END SUBROUTINE MasterGetInterpolationFromQuadrature1_

!----------------------------------------------------------------------------
!                                                    MasterGetInterpolation_
!----------------------------------------------------------------------------

PURE SUBROUTINE MasterGetInterpolationFromQuadrature2_(ans, scale, nsd, &
                                                       nips, val, valStart, &
                                                       valEnd, ansStart, &
                                                       ansEnd)
  REAL(DFP), INTENT(INOUT) :: ans(:)
  REAL(DFP), INTENT(IN) :: scale
  INTEGER(I4B), INTENT(IN) :: nsd, nips
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: valStart
  INTEGER(I4B), INTENT(OUT) :: valEnd
  INTEGER(I4B), INTENT(IN) :: ansStart
  INTEGER(I4B), INTENT(OUT) :: ansEnd

  INTEGER(I4B) :: ii, tsize

  tsize = nips * nsd
  valEnd = valStart + tsize
  ansEnd = ansStart + tsize

  DO ii = 1, tsize
    ans(ansStart + ii) = ans(ansStart + ii) + scale * val(valStart + ii)
  END DO
END SUBROUTINE MasterGetInterpolationFromQuadrature2_

!----------------------------------------------------------------------------
!                                                    MasterGetInterpolation_
!----------------------------------------------------------------------------

PURE SUBROUTINE MasterGetInterpolationFromQuadrature3_(ans, scale, nsd, &
                                                       spaceIndx, val, &
                                                       valStart, valEnd)
  REAL(DFP), INTENT(INOUT) :: ans(:)
  REAL(DFP), INTENT(IN) :: scale
  INTEGER(I4B), INTENT(IN) :: nsd, spaceIndx
  REAL(DFP), INTENT(IN) :: val(:)
  INTEGER(I4B), INTENT(IN) :: valStart
  INTEGER(I4B), INTENT(OUT) :: valEnd

  INTEGER(I4B) :: istart, iend

  istart = (spaceIndx - 1) * nsd + 1 + valStart
  iend = spaceIndx * nsd + valStart
  ans(1:nsd) = ans(1:nsd) + scale * val(istart:iend)

  valEnd = valStart + nsd
END SUBROUTINE MasterGetInterpolationFromQuadrature3_

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorConstantGetInterpolation_1
INTEGER(I4B) :: ii

nrow = obj%s(1)
ncol = nips
IF (.NOT. addContribution) ans(1:nrow, 1:ncol) = 0.0_DFP

DO ii = 1, ncol
  ans(1:nrow, ii) = ans(1:nrow, ii) + scale * obj%val(1:nrow)
END DO
END PROCEDURE VectorConstantGetInterpolation_1

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorConstantGetInterpolation_2
INTEGER(I4B) :: ii, ips, ansStart, nsd, tsize

nsd = obj%s(1)
tsize = nsd * nips
ansStart = (timeIndx - 1) * ans%s(1) * ans%s(2)

IF (.NOT. addContribution) ans%val(ansStart + 1:ansStart + tsize) = 0.0_DFP

! the constant vector is the same at every quadrature point
DO ips = 1, nips
  DO ii = 1, nsd
    ans%val(ansStart + ii) = ans%val(ansStart + ii) + scale * obj%val(ii)
  END DO
  ansStart = ansStart + nsd
END DO

END PROCEDURE VectorConstantGetInterpolation_2

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorConstantGetInterpolation_3
tsize = obj%s(1)
IF (.NOT. addContribution) ans(1:tsize) = 0.0_DFP
ans(1:tsize) = ans(1:tsize) + scale * obj%val(1:tsize)
END PROCEDURE VectorConstantGetInterpolation_3

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorSpaceGetInterpolation_1
INTEGER(I4B) :: valEnd

nrow = obj%s(1)
ncol = nips
IF (.NOT. addContribution) ans(1:nrow, 1:ncol) = 0.0_DFP

SELECT CASE (obj%defineon)
CASE (TypeFEVariableOpt%nodal)
  !! Nodal Vector Space
  !! Convert nodal values to quadrature values by using N(:,:)
  !! make sure nns .LE. obj%len

  CALL MasterGetInterpolationFromNodal1_(ans=ans, scale=scale, N=N, nns=nns, &
                                         nsd=nrow, nips=nips, val=obj%val, &
                                         valStart=0, valEnd=valEnd)

CASE (TypeFEVariableOpt%quadrature)
  !! No need for interpolation, just returnt the quadrature values
  !! make sure nips .LE. obj%len

  CALL MasterGetInterpolationFromQuadrature1_(ans=ans, scale=scale, &
                                              nsd=nrow, nips=nips, &
                                              val=obj%val, valStart=0, &
                                              valEnd=valEnd)

END SELECT

END PROCEDURE VectorSpaceGetInterpolation_1

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

! Following points should be noted
! obj%s(1) and ans%s(1) should be same
! ans%s(2) and nips should be same
! when obj var type is quadrature, then nips should be same as obj%s(2)
MODULE PROCEDURE VectorSpaceGetInterpolation_2
INTEGER(I4B) :: ansStart, valStart, valEnd, ansEnd, nsd

nsd = obj%s(1)
ansStart = (timeIndx - 1) * ans%s(1) * ans%s(2)
ansEnd = ansStart + ans%s(1) * ans%s(2)
valStart = 0

IF (.NOT. addContribution) ans%val(1 + ansStart:ansEnd) = 0.0_DFP

SELECT CASE (obj%defineon)
CASE (TypeFEVariableOpt%nodal)
  CALL MasterGetInterpolationFromNodal2_(ans=ans%val, scale=scale, N=N, &
                                         nns=nns, nsd=nsd, nips=nips, &
                                         val=obj%val, &
                                         valStart=valStart, valEnd=valEnd, &
                                         ansStart=ansStart, ansEnd=ansEnd)

CASE (TypeFEVariableOpt%quadrature)
  CALL MasterGetInterpolationFromQuadrature2_(ans=ans%val, scale=scale, &
                                              nsd=nsd, nips=nips, &
                                              val=obj%val, &
                                              valStart=valStart, &
                                              valEnd=valEnd, &
                                              ansStart=ansStart, &
                                              ansEnd=ansEnd)

END SELECT
END PROCEDURE VectorSpaceGetInterpolation_2

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

! obj%defineon is nodal
!
! Nodal Vector Space
! Convert nodal values to quadrature values by using N(:,:)
! make sure nns .LE. obj%len
!
! obj%defineon is quadrature
! No need for interpolation, just returnt the quadrature values
! make sure nips .LE. obj%len
MODULE PROCEDURE VectorSpaceGetInterpolation_3
INTEGER(I4B) :: valEnd

tsize = obj%s(1)
IF (.NOT. addContribution) ans(1:tsize) = 0.0_DFP

SELECT CASE (obj%defineon)
CASE (TypeFEVariableOpt%nodal)

  CALL MasterGetInterpolationFromNodal3_(ans=ans, scale=scale, N=N, nns=nns, &
                                         nsd=tsize, spaceIndx=spaceIndx, &
                                         val=obj%val, valStart=0, &
                                         valEnd=valEnd)

CASE (TypeFEVariableOpt%quadrature)
  CALL MasterGetInterpolationFromQuadrature3_(ans=ans, scale=scale, &
                                              nsd=tsize, &
                                              spaceIndx=spaceIndx, &
                                              val=obj%val, valStart=0, &
                                              valEnd=valEnd)

END SELECT

END PROCEDURE VectorSpaceGetInterpolation_3

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorSpaceTimeGetInterpolation_1
INTEGER(I4B) :: aa, valStart, valEnd
REAL(DFP) :: myscale
LOGICAL(LGT), PARAMETER :: yes = .TRUE.

nrow = obj%s(1)
ncol = nips
IF (.NOT. addContribution) ans(1:nrow, 1:ncol) = 0.0_DFP

SELECT CASE (obj%defineon)
CASE (TypeFEVariableOpt%nodal)
  !! Convert nodal values to quadrature values by using N
  !! make sure nns .LE. obj%len
  !! obj%s(1) denotes the nsd in ans
  !! obj%s(2) should be atleast nns
  !! obj%s(3) should be atleast nnt

  DO aa = 1, nnt
    myscale = scale * T(aa)
    valStart = (aa - 1) * obj%s(1) * obj%s(2)
    CALL MasterGetInterpolationFromNodal1_(ans=ans, scale=myscale, N=N, &
                                           nns=nns, nsd=nrow, nips=nips, &
                                           val=obj%val, valStart=valStart, &
                                           valEnd=valEnd)
  END DO

CASE (TypeFEVariableOpt%quadrature)
  !! No need for interpolation, just returnt the quadrature values
  !! make sure nips .LE. obj%len

  valStart = (timeIndx - 1) * obj%s(1) * obj%s(2)
  CALL MasterGetInterpolationFromQuadrature1_(ans=ans, scale=scale, &
                                              nsd=nrow, nips=nips, &
                                              val=obj%val, &
                                              valStart=valStart, &
                                              valEnd=valEnd)

END SELECT

END PROCEDURE VectorSpaceTimeGetInterpolation_1

!----------------------------------------------------------------------------
!                                                         GetInterpolation_
!----------------------------------------------------------------------------

! Convert nodal values to quadrature values by using N
! make sure nns .LE. obj%len
! obj%s(1) denotes the nsd in ans
! obj%s(2) should be atleast nns
! obj%s(3) should be atleast nnt
!
! No need for interpolation, just returnt the quadrature values
! make sure nips .LE. obj%len
MODULE PROCEDURE VectorSpaceTimeGetInterpolation_2
INTEGER(I4B) :: ansStart, ansEnd, valStart, valEnd, nsd, aa
REAL(DFP) :: myscale
LOGICAL(LGT), PARAMETER :: yes = .TRUE.

nsd = obj%s(1)
ansStart = (timeIndx - 1) * ans%s(1) * ans%s(2)
ansEnd = ansStart + ans%s(1) * ans%s(2)
valStart = 0

IF (.NOT. addContribution) ans%val(1 + ansStart:ansEnd) = 0.0_DFP

SELECT CASE (obj%defineon)

CASE (TypeFEVariableOpt%nodal)
  DO aa = 1, nnt
    myscale = scale * T(aa)
    valStart = (aa - 1) * obj%s(1) * obj%s(2)
    CALL MasterGetInterpolationFromNodal2_(ans=ans%val, scale=myscale, N=N, &
                                           nns=nns, nsd=nsd, nips=nips, &
                                           val=obj%val, valStart=valStart, &
                                           valEnd=valEnd, ansStart=ansStart, &
                                           ansEnd=ansEnd)
  END DO

CASE (TypeFEVariableOpt%quadrature)
  valStart = (timeIndx - 1) * obj%s(1) * obj%s(2)
  CALL MasterGetInterpolationFromQuadrature2_(ans=ans%val, scale=scale, &
                                              nsd=nsd, nips=nips, &
                                              val=obj%val, &
                                              valStart=valStart, &
                                              valEnd=valEnd, &
                                              ansStart=ansStart, &
                                              ansEnd=ansEnd)

END SELECT

END PROCEDURE VectorSpaceTimeGetInterpolation_2

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

! obj%defineon is nodal
!
! Convert nodal values to quadrature values by using N
!
! make sure nns .LE. obj%len
! obj%s(1) denotes the nsd in ans
! obj%s(2) should be atleast nns
! obj%s(3) should be atleast nnt
!
! obj%defineon is quadrature
!
! No need for interpolation, just return the quadrature values
! make sure nips .LE. obj%len
MODULE PROCEDURE VectorSpaceTimeGetInterpolation_3
INTEGER(I4B) :: aa, valStart, valEnd
REAL(DFP) :: myscale
LOGICAL(LGT), PARAMETER :: yes = .TRUE.

tsize = obj%s(1)
IF (.NOT. addContribution) ans(1:tsize) = 0.0_DFP

SELECT CASE (obj%defineon)
CASE (TypeFEVariableOpt%nodal)

  DO aa = 1, nnt
    myscale = scale * T(aa)
    valStart = (aa - 1) * obj%s(1) * obj%s(2)
    CALL MasterGetInterpolationFromNodal3_(ans=ans, scale=myscale, N=N, &
                                           nns=nns, nsd=tsize, &
                                           spaceIndx=spaceIndx, &
                                           val=obj%val, valStart=valStart, &
                                           valEnd=valEnd)
  END DO

CASE (TypeFEVariableOpt%quadrature)

  valStart = obj%s(2) * tsize * (timeIndx - 1)
  CALL MasterGetInterpolationFromQuadrature3_(ans=ans, scale=scale, &
                                              nsd=tsize, &
                                              spaceIndx=spaceIndx, &
                                              val=obj%val, &
                                              valStart=valStart, &
                                              valEnd=valEnd)

END SELECT

END PROCEDURE VectorSpaceTimeGetInterpolation_3

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorTimeGetInterpolation_1
INTEGER(I4B) :: ips, tsize

nrow = obj%s(1)
ncol = nips

! the value is the same at every space point
DO ips = 1, nips
  CALL GetInterpolation_( &
    obj=obj, rank=rank, vartype=vartype, N=N, nns=nns, spaceIndx=ips, &
    timeIndx=timeIndx, T=T, nnt=nnt, scale=scale, &
    addContribution=addContribution, ans=ans(:, ips), tsize=tsize)
END DO
END PROCEDURE VectorTimeGetInterpolation_1

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorTimeGetInterpolation_2
INTEGER(I4B) :: ips, tsize, nsd, ansStart

nsd = obj%s(1)
ansStart = (timeIndx - 1) * ans%s(1) * ans%s(2)

! the value is the same at every space point
DO ips = 1, nips
  CALL GetInterpolation_( &
    obj=obj, rank=rank, vartype=vartype, N=N, nns=nns, spaceIndx=ips, &
    timeIndx=timeIndx, T=T, nnt=nnt, scale=scale, &
    addContribution=addContribution, &
    ans=ans%val(ansStart + 1:ansStart + nsd), tsize=tsize)
  ansStart = ansStart + nsd
END DO
END PROCEDURE VectorTimeGetInterpolation_2

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

! obj%s(1) is the number of components, obj%s(2) the number of time points
MODULE PROCEDURE VectorTimeGetInterpolation_3
INTEGER(I4B) :: aa, valEnd

tsize = obj%s(1)
IF (.NOT. addContribution) ans(1:tsize) = 0.0_DFP

! the time points of obj are stored like the space points of a space
! variable, so spaceIndx below is the time point
SELECT CASE (obj%defineon)
CASE (TypeFEVariableOpt%nodal)

  DO aa = 1, nnt
    CALL MasterGetInterpolationFromQuadrature3_( &
      ans=ans, scale=scale * T(aa), nsd=tsize, spaceIndx=aa, val=obj%val, &
      valStart=0, valEnd=valEnd)
  END DO

CASE (TypeFEVariableOpt%quadrature)

  CALL MasterGetInterpolationFromQuadrature3_( &
    ans=ans, scale=scale, nsd=tsize, spaceIndx=timeIndx, val=obj%val, &
    valStart=0, valEnd=valEnd)

CASE DEFAULT
  ! obj has no values to interpolate

END SELECT
END PROCEDURE VectorTimeGetInterpolation_3

!----------------------------------------------------------------------------
!                                                    VectorGetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorGetInterpolation_3
INTEGER(I4B) :: vartype

vartype = obj%varType

SELECT CASE (vartype)
CASE (TypeFEVariableOpt%constant)
  CALL GetInterpolation_( &
    obj=obj, rank=rank, vartype=TypeFEVariableConstant, N=N, nns=nns, &
    spaceIndx=spaceIndx, timeIndx=timeIndx, scale=scale, ans=ans, &
    tsize=tsize, addContribution=addContribution)

CASE (TypeFEVariableOpt%space)
  CALL GetInterpolation_( &
    obj=obj, rank=rank, vartype=TypeFEVariableSpace, N=N, nns=nns, &
    spaceIndx=spaceIndx, timeIndx=timeIndx, scale=scale, ans=ans, &
    tsize=tsize, addContribution=addContribution)

CASE (TypeFEVariableOpt%time)
  CALL GetInterpolation_( &
    obj=obj, rank=rank, vartype=TypeFEVariableTime, N=N, nns=nns, &
    spaceIndx=spaceIndx, timeIndx=timeIndx, T=T, nnt=nnt, scale=scale, &
    ans=ans, tsize=tsize, addContribution=addContribution)

CASE (TypeFEVariableOpt%spacetime)
  CALL GetInterpolation_( &
    obj=obj, rank=rank, vartype=TypeFEVariableSpaceTime, N=N, nns=nns, &
    spaceIndx=spaceIndx, timeIndx=timeIndx, T=T, nnt=nnt, scale=scale, &
    ans=ans, tsize=tsize, addContribution=addContribution)

CASE DEFAULT
#ifdef DEBUG_VER
  ! the routine is PURE, so it cannot call ErrorMsg
  ERROR STOP "FEVariable GetInterpolation_: vartype is not supported"
#endif
  tsize = 0

END SELECT
END PROCEDURE VectorGetInterpolation_3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

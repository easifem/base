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

SUBMODULE(MassMatrix_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE ConvertUtility, ONLY: Convert_
USE ElemshapeData_Method, ONLY: GetInterpolation_
USE FEVariable_Method, ONLY: FEVariableGetInterpolation_ => GetInterpolation_
USE FEVariable_Method, ONLY: FEVariableSize => Size
USE InputUtility, ONLY: Input
USE ProductUtility, ONLY: OTimesTilda_
USE ProductUtility, ONLY: OuterProd_
USE ReallocateUtility, ONLY: Reallocate
USE RealMatrix_Method, ONLY: MakeDiagonalCopies
USE RealMatrix_Method, ONLY: MakeDiagonalCopies_
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                MassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix1
INTEGER(I4B) :: nrow, ncol, opt0

opt0 = Input(option=opt, default=math%one_i)
nrow = test%nns * opt0
ncol = trial%nns * opt0
CALL Reallocate(ans, nrow, ncol)
CALL MassMatrix_(test=test, trial=trial, ans=ans, nrow=nrow, ncol=ncol, &
                 opt=opt0)
END PROCEDURE obj_MassMatrix1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_1
REAL(DFP) :: realval
INTEGER(I4B) :: ii, jj, ips, opt0
LOGICAL(LGT) :: isok

nrow = test%nns
ncol = trial%nns
opt0 = Input(default=math%one_i, option=opt)
ans(1:nrow * opt0, 1:ncol * opt0) = math%zero

DO ips = 1, trial%nips
  realval = trial%js(ips) * trial%ws(ips) * trial%thickness(ips)

  CALL OuterProd_( &
    a=test%N(1:nrow, ips), b=trial%N(1:ncol, ips), nrow=ii, ncol=jj, &
    ans=ans, scale=realval, anscoeff=math%one)
END DO

isok = opt0 .GT. 1
IF (isok) THEN
  CALL MakeDiagonalCopies_(mat=ans, ncopy=opt0, nrow=nrow, ncol=ncol)
  nrow = opt0 * nrow
  ncol = opt0 * ncol
END IF
END PROCEDURE obj_MassMatrix_1

!----------------------------------------------------------------------------
!                                                                MassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix2
INTEGER(I4B) :: nrow, ncol, opt0

opt0 = Input(option=opt, default=math%one_i)
nrow = test%nns * opt0
ncol = trial%nns * opt0
CALL Reallocate(ans, nrow, ncol)
CALL MassMatrix_(test=test, trial=trial, ans=ans, nrow=nrow, ncol=ncol, &
                 opt=opt0, rho=rho, rhorank=rhorank)
END PROCEDURE obj_MassMatrix2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_2
INTEGER(I4B) :: ips, i1, i2, opt0
REAL(DFP) :: realval, rhobar, T(0)
LOGICAL(LGT) :: isok

opt0 = Input(default=math%one_i, option=opt)
nrow = test%nns
ncol = trial%nns
ans(1:nrow * opt0, 1:ncol * opt0) = math%zero

DO ips = 1, test%nips

  CALL FEVariableGetInterpolation_( &
    obj=rho, RANK=rhorank, N=test%N, nns=test%nns, spaceIndx=ips, &
    timeIndx=math%one_i, T=T, nnt=math%zero_i, scale=math%one, &
    addContribution=math%no, ans=rhobar)

  realval = rhobar * trial%js(ips) * trial%ws(ips) * trial%thickness(ips)

  CALL OuterProd_( &
    a=test%N(1:nrow, ips), b=trial%N(1:ncol, ips), nrow=i1, ncol=i2, &
    ans=ans, scale=realval, anscoeff=math%one)
END DO

isok = opt0 .GT. 1
IF (isok) THEN
  CALL MakeDiagonalCopies_(mat=ans, ncopy=opt0, nrow=nrow, ncol=ncol)
  nrow = opt0 * nrow
  ncol = opt0 * ncol
END IF
END PROCEDURE obj_MassMatrix_2

!----------------------------------------------------------------------------
!                                                                MassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix3
INTEGER(I4B) :: nrow, ncol, tcomp, trow, tcol

tcomp = FEVariableSize(obj=rho, dim=1)
CALL MassMatrix3BlockSize(opt=opt, tcomp=tcomp, trow=trow, tcol=tcol)
CALL Reallocate(ans, test%nns * trow, trial%nns * tcol)
CALL MassMatrix_(test=test, trial=trial, rho=rho, rhorank=rhorank, &
                 opt=opt, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_MassMatrix3

!----------------------------------------------------------------------------
!                                                                MassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_3
INTEGER(I4B) :: ips, ii, jj, i1, i2, r1, c1, tcomp, trow, tcol, nns1, nns2
REAL(DFP) :: realval, coeff, T(0), vbar(rho%s(1))
LOGICAL(LGT) :: isok

nns1 = test%nns
nns2 = trial%nns
tcomp = FEVariableSize(obj=rho, dim=1)
CALL MassMatrix3BlockSize(opt=opt, tcomp=tcomp, trow=trow, tcol=tcol)

nrow = nns1 * trow
ncol = nns2 * tcol
ans(1:nrow, 1:ncol) = math%zero

isok = (nrow .GT. 0) .AND. (ncol .GT. 0)
IF (.NOT. isok) RETURN

DO ips = 1, test%nips

  CALL FEVariableGetInterpolation_( &
    obj=rho, RANK=rhorank, N=test%N, nns=test%nns, spaceIndx=ips, &
    timeIndx=math%one_i, T=T, nnt=math%zero_i, scale=math%one, &
    addContribution=math%no, ans=vbar, tsize=i1)

  realval = trial%js(ips) * trial%ws(ips) * trial%thickness(ips)

  DO jj = 1, tcol
    DO ii = 1, trow

      SELECT CASE (opt)
      CASE (1)
        coeff = vbar(ii)
      CASE (2)
        coeff = vbar(jj)
      CASE (3)
        coeff = math%zero
        IF (ii .EQ. jj) coeff = vbar(ii)
      CASE DEFAULT
        coeff = vbar(ii) * vbar(jj)
      END SELECT

      r1 = (ii - 1) * nns1
      c1 = (jj - 1) * nns2

      CALL OuterProd_( &
        a=test%N(1:nns1, ips), b=trial%N(1:nns2, ips), nrow=i1, ncol=i2, &
        ans=ans(r1 + 1:r1 + nns1, c1 + 1:c1 + nns2), &
        scale=realval * coeff, anscoeff=math%one)

    END DO
  END DO
END DO
END PROCEDURE obj_MassMatrix_3

!----------------------------------------------------------------------------
!                                                      MassMatrix3BlockSize
!----------------------------------------------------------------------------

! Number of block rows and columns for each opt of obj_MassMatrix_3.
! Both are zero if opt is not valid.
PURE SUBROUTINE MassMatrix3BlockSize(opt, tcomp, trow, tcol)
  INTEGER(I4B), INTENT(IN) :: opt
  !! Layout of the matrix, from 1 to 4
  INTEGER(I4B), INTENT(IN) :: tcomp
  !! Number of components of the vector density
  INTEGER(I4B), INTENT(OUT) :: trow
  !! Number of block rows
  INTEGER(I4B), INTENT(OUT) :: tcol
  !! Number of block columns

  SELECT CASE (opt)
  CASE (1)
    trow = tcomp
    tcol = 1
  CASE (2)
    trow = 1
    tcol = tcomp
  CASE (3, 4)
    trow = tcomp
    tcol = tcomp
  CASE DEFAULT
    trow = 0
    tcol = 0
  END SELECT
END SUBROUTINE MassMatrix3BlockSize

!----------------------------------------------------------------------------
!                                                                MassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix4
INTEGER(I4B) :: rhobar_i, rhobar_j, nns1, nns2
REAL(DFP), ALLOCATABLE :: m4(:, :, :, :)

rhobar_i = FEVariableSize(obj=rho, dim=1)
rhobar_j = FEVariableSize(obj=rho, dim=2)
nns1 = test%nns
nns2 = trial%nns

CALL Reallocate(m4, nns1, nns2, rhobar_i, rhobar_j)
CALL Reallocate(ans, nns1 * rhobar_i, nns2 * rhobar_j)

CALL MassMatrix_(test=test, trial=trial, rho=rho, rhorank=rhorank, &
                 ans=ans, nrow=nns1, ncol=nns2, m4=m4)
! nns1 and nns2 are dummary values here as we dont use them

DEALLOCATE (m4)
END PROCEDURE obj_MassMatrix4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_4
INTEGER(I4B) :: ips, rhobar_i, rhobar_j, nns1, nns2
INTEGER(I4B) :: i1, i2, i3, i4
REAL(DFP) :: realval, T(0), &
             rhobar(varopt%defaultMatrixSize, varopt%defaultMatrixSize)

! main

rhobar_i = FEVariableSize(obj=rho, dim=1)
rhobar_j = FEVariableSize(obj=rho, dim=2)
nns1 = test%nns
nns2 = trial%nns

! nrow = nns1 * rhobar_i
! ncol = nns2 * rhobar_j

m4(1:nns1, 1:nns2, 1:rhobar_i, 1:rhobar_j) = math%zero

DO ips = 1, test%nips

  CALL FEVariableGetInterpolation_( &
    obj=rho, RANK=rhorank, N=test%N, nns=test%nns, spaceIndx=ips, &
    timeIndx=math%one_i, T=T, nnt=math%zero_i, scale=math%one, &
    addContribution=math%no, ans=rhobar, nrow=i1, ncol=i2)

  realval = trial%js(ips) * trial%ws(ips) * trial%thickness(ips)

  CALL OuterProd_(a=test%N(1:nns1, ips), b=trial%N(1:nns2, ips), &
                  c=rhobar(1:rhobar_i, 1:rhobar_j), &
                  scale=realval, anscoeff=math%one, &
                  ans=m4, dim1=i1, dim2=i2, dim3=i3, dim4=i4)
END DO

CALL Convert_(from=m4(1:nns1, 1:nns2, 1:rhobar_i, 1:rhobar_j), &
              to=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_MassMatrix_4

!----------------------------------------------------------------------------
!                                                                MassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix5
INTEGER(I4B) :: nrow, ncol

nrow = test%nns * trial%nsd
ncol = trial%nns * trial%nsd
CALL Reallocate(ans, nrow, ncol)
CALL MassMatrix_(test=test, trial=trial, lambda=lambda, mu=mu, rho=rho, &
                 lambdaRank=lambdaRank, muRank=muRank, rhoRank=rhoRank, &
                 ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_MassMatrix5

!----------------------------------------------------------------------------
!                                                                MassMatrix_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_5
INTEGER(I4B) :: ips, ii, jj, i1, i2, r1, c1, nsd, nns1, nns2
REAL(DFP) :: realval, lambdaBar, muBar, rhoBar, acoeff, bcoeff, coeff

nsd = trial%nsd
nns1 = test%nns
nns2 = trial%nns
nrow = nns1 * nsd
ncol = nns2 * nsd
ans(1:nrow, 1:ncol) = math%zero

lambdaBar = math%zero
muBar = math%zero
rhoBar = math%zero

DO ips = 1, trial%nips

  CALL GetInterpolation_( &
    obj=trial, ans=lambdaBar, val=lambda, scale=math%one, &
    addContribution=math%no, timeIndx=math%one_i, spaceIndx=ips)

  CALL GetInterpolation_( &
    obj=trial, ans=muBar, val=mu, scale=math%one, &
    addContribution=math%no, timeIndx=math%one_i, spaceIndx=ips)

  CALL GetInterpolation_( &
    obj=trial, ans=rhoBar, val=rho, scale=math%one, &
    addContribution=math%no, timeIndx=math%one_i, spaceIndx=ips)

  bcoeff = SQRT(rhoBar * muBar)
  acoeff = SQRT(rhoBar * (lambdaBar + 2.0_DFP * muBar)) - bcoeff

  realval = trial%js(ips) * trial%ws(ips) * trial%thickness(ips)

  DO jj = 1, nsd
    DO ii = 1, nsd

      coeff = acoeff * test%normal(ii, ips) * trial%normal(jj, ips)
      IF (ii .EQ. jj) coeff = coeff + bcoeff

      r1 = (ii - 1) * nns1
      c1 = (jj - 1) * nns2

      CALL OuterProd_( &
        a=test%N(1:nns1, ips), b=trial%N(1:nns2, ips), nrow=i1, ncol=i2, &
        ans=ans(r1 + 1:r1 + nns1, c1 + 1:c1 + nns2), &
        scale=realval * coeff, anscoeff=math%one)

    END DO
  END DO
END DO
END PROCEDURE obj_MassMatrix_5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_6
REAL(DFP) :: realval
INTEGER(I4B) :: ii, jj, ips

nrow = nns1
ncol = nns2
ans(1:nrow, 1:ncol) = 0.0

DO ips = 1, nips
  realval = js(ips) * ws(ips) * thickness(ips)

  CALL OuterProd_( &
    a=N(1:nrow, ips), b=M(1:ncol, ips), nrow=ii, ncol=jj, &
    ans=ans, scale=realval, anscoeff=math%one)
END DO
END PROCEDURE obj_MassMatrix_6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_7
LOGICAL(LGT) :: isok
INTEGER(I4B) :: a, b, c, d, mynns1, mynns2

IF (.NOT. skipVertices) THEN
  CALL MassMatrix_( &
    N=N, M=M, js=js, ws=ws, thickness=thickness, &
    nips=nips, nns1=nns1, nns2=nns2, ans=ans, nrow=nrow, ncol=ncol)
  RETURN
END IF

isok = (nns1 .GT. tVertices) .AND. (nns2 .GT. tVertices)
IF (.NOT. isok) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

a = tVertices + 1
b = nns1
c = tVertices + 1
d = nns2
mynns1 = nns1 - tVertices
mynns2 = nns2 - tVertices

CALL MassMatrix_( &
  N=N(a:b, :), M=M(c:d, :), js=js, ws=ws, thickness=thickness, &
  nips=nips, nns1=mynns1, nns2=mynns2, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_MassMatrix_7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_8
INTEGER(I4B) :: ips, ipt
REAL(DFP) :: realval

nrow = nnt1 * nns1
ncol = nnt2 * nns2
ans(1:nrow, 1:ncol) = 0.0

DO ipt = 1, nipt
  DO ips = 1, nips

    realval = ws(ips) * js(ips) * spaceThickness(ips) * &
      wt(ipt) * jt(ipt) * timeThickness(ipt)

    CALL OTimesTilda_(a=timeN(1:nnt1, ipt), b=timeM(1:nnt2, ipt), &
                      c=spaceN(1:nns1, ips), d=spaceM(1:nns2, ips), ans=ans, &
                      nrow=nrow, ncol=ncol, anscoeff=math%one, scale=realval)

  END DO
END DO
END PROCEDURE obj_MassMatrix_8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_9
LOGICAL(LGT) :: donothing
INTEGER(I4B) :: a, b, c, d, e, f, g, h, mynns1, mynns2, mynnt1, mynnt2

IF (.NOT. skipVertices) THEN
  CALL MassMatrix_( &
    spaceN=spaceN, spaceM=spaceM, timeN=timeN, timeM=timeM, js=js, ws=ws, &
    jt=jt, wt=wt, spaceThickness=spaceThickness, &
    timeThickness=timeThickness, nips=nips, nns1=nns1, nns2=nns2, &
    nipt=nipt, nnt1=nnt1, nnt2=nnt2, ans=ans, nrow=nrow, ncol=ncol)
  RETURN
END IF

donothing = (nns1 .LE. tSpaceVertices) &
            .OR. (nns2 .LE. tSpaceVertices) &
            .OR. (nnt1 .LE. tTimeVertices) &
            .OR. (nnt2 .LE. tTimeVertices)

IF (donothing) THEN
  nrow = 0
  ncol = 0
  RETURN
END IF

a = tSpaceVertices + 1
b = nns1
c = tSpaceVertices + 1
d = nns2
e = tTimeVertices + 1
f = nnt1
g = tTimeVertices + 1
h = nnt2

mynns1 = nns1 - tSpaceVertices
mynns2 = nns2 - tSpaceVertices
mynnt1 = nnt1 - tTimeVertices
mynnt2 = nnt2 - tTimeVertices

CALL MassMatrix_( &
  spaceN=spaceN(a:b, :), spaceM=spaceM(c:d, :), timeN=timeN(e:f, :), &
  timeM=timeM(g:h, :), js=js, ws=ws, jt=jt, wt=wt, &
  spaceThickness=spaceThickness, timeThickness=timeThickness, nips=nips, &
  nns1=mynns1, nns2=mynns2, nipt=nipt, nnt1=mynnt1, nnt2=mynnt2, ans=ans, &
  nrow=nrow, ncol=ncol)

END PROCEDURE obj_MassMatrix_9

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_MassMatrix_10
REAL(DFP) :: realval
INTEGER(I4B) :: ii, jj, ips

nrow = nns1
ncol = nns2
ans(1:nrow, 1:ncol) = ansCoeff * ans(1:nrow, 1:ncol)

DO ips = 1, nips
  realval = js(ips) * ws(ips) * thickness(ips) * scale

  CALL OuterProd_( &
    a=N(1:nrow, ips), b=M(1:ncol, ips), nrow=ii, ncol=jj, &
    ans=ans, scale=realval, anscoeff=math%one)
END DO
END PROCEDURE obj_MassMatrix_10

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

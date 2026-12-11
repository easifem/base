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

SUBMODULE(StiffnessMatrix_Method) Methods
USE ReallocateUtility, ONLY: Reallocate
USE ElemShapeData_Method, ONLY: GetInterpolation
USE ElemShapeData_Method, ONLY: GetInterpolation_
USE BaseType, ONLY: math => TypeMathOpt
USE InputUtility, ONLY: Input
USE FEVariable_Method, ONLY: GetLambdaFromYoungsModulus
USE FEVariable_Method, ONLY: FEVariableDeallocate => DEALLOCATE
USE ProductUtility, ONLY: OuterProd_

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           StiffnessMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix1
INTEGER(I4B) :: nrow, ncol

nrow = test%nns * test%nsd
ncol = trial%nns * trial%nsd
CALL Reallocate(ans, nrow, ncol)
CALL StiffnessMatrix_(test=test, trial=trial, Cijkl=Cijkl, &
                      ans=ans, nrow=nrow, ncol=ncol)

END PROCEDURE obj_StiffnessMatrix1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix1_
REAL(DFP) :: Cbar(test%nsd * (test%nsd + 1) / 2, &
                  trial%nsd * (trial%nsd + 1) / 2, &
                  trial%nips), &
             Ce(test%nsd * test%nsd, trial%nsd * trial%nsd), &
             BMat1(test%nsd * test%nns, trial%nsd * trial%nsd), &
             BMat2(trial%nsd * trial%nns, trial%nsd * trial%nsd)
INTEGER(I4B) :: nips, nns1, nns2, ips, nsd, ii, jj, kk
INTEGER(I4B) :: indx(3, 3)
REAL(DFP) :: realval

nns1 = test%nns
nns2 = trial%nns
nips = trial%nips
nsd = trial%nsd
nrow = nns1 * nsd
ncol = nns2 * nsd
ans(1:nrow, 1:ncol) = 0.0

CALL GetInterpolation_(obj=test, ans=CBar, val=Cijkl, &
                       dim1=ii, dim2=jj, dim3=kk)

SELECT CASE (nsd)
CASE (1)
  indx(1, 1) = 1
CASE (2)
  indx(1:2, 1:2) = RESHAPE([1, 3, 3, 2], [2, 2])
CASE (3)
  indx(1:3, 1:3) = RESHAPE([1, 4, 6, 4, 2, 5, 6, 5, 3], [3, 3])
CASE DEFAULT
END SELECT

BMat1 = 0.0_DFP
BMat2 = 0.0_DFP

DO ips = 1, nips
  realval = trial%ws(ips) * trial%js(ips) * trial%thickness(ips)

  DO jj = 1, nsd
    DO ii = 1, nsd
      Ce((ii - 1) * nsd + 1:ii * nsd, (jj - 1) * nsd + 1:jj * nsd) &
        = CBar(indx(1:nsd, ii), indx(1:nsd, jj), ips)
    END DO
  END DO

  DO ii = 1, nsd
    BMat1((ii - 1) * nns1 + 1:ii * nns1, (ii - 1) * nsd + 1:ii * nsd) = &
      test%dNdXt(1:nns1, 1:nsd, ips)
    BMat2((ii - 1) * nns2 + 1:ii * nns2, (ii - 1) * nsd + 1:ii * nsd) = &
      trial%dNdXt(1:nns2, 1:nsd, ips)
  END DO

  ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) + &
                        realval * MATMUL(MATMUL(BMat1, Ce), TRANSPOSE(BMat2))

END DO

END PROCEDURE obj_StiffnessMatrix1_

!----------------------------------------------------------------------------
!                                                           StiffnessMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix2
INTEGER(I4B) :: nrow, ncol

nrow = test%nns * test%nsd
ncol = trial%nns * trial%nsd
CALL Reallocate(ans, nrow, ncol)

CALL StiffnessMatrix_(test=test, trial=trial, lambda=lambda, mu=mu, &
                      isLambdaYoungsModulus=isLambdaYoungsModulus, &
                      ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_StiffnessMatrix2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix2_
REAL(DFP) :: lambdaBar(trial%nips), muBar(trial%nips), &
             Ke11(test%nns, trial%nns)
REAL(DFP) :: realval
REAL(DFP) :: real1, real2, real3
INTEGER(I4B) :: nns1, nns2, nips, nsd, c1, c2, ii, jj, &
                r1, r2, ips, kk, ll
LOGICAL(LGT) :: abool
TYPE(FEVariable_) :: lambda0

abool = Input(default=math%no, option=isLambdaYoungsModulus)
IF (abool) THEN
  CALL GetLambdaFromYoungsModulus(lambda=lambda0, &
                                  youngsModulus=lambda, shearModulus=mu)
ELSE
  lambda0 = lambda
END IF

nns1 = test%nns
nns2 = trial%nns
nips = trial%nips
nsd = trial%nsd
nrow = nns1 * nsd
ncol = nns2 * nsd
ans(1:nrow, 1:ncol) = math%zero

CALL GetInterpolation_(obj=test, ans=lambdaBar, val=lambda0, tsize=ii)
CALL GetInterpolation_(obj=test, ans=muBar, val=mu, tsize=ii)

DO ips = 1, nips

  realval = trial%ws(ips) * trial%js(ips) * trial%thickness(ips)
  real1 = muBar(ips) * realval
  real2 = (lambdaBar(ips) + muBar(ips)) * realval
  real3 = lambdaBar(ips) * realval
  c1 = 0
  c2 = 0

  DO jj = 1, nsd
    c1 = c2 + 1
    c2 = jj * nns2
    r1 = 0
    r2 = 0
    DO ii = 1, nsd
      r1 = r2 + 1
      r2 = ii * nns1
      IF (ii .EQ. jj) THEN
        Ke11(1:nns1, 1:nns2) = real1 * MATMUL( &
                               test%dNdXt(1:nns1, 1:nsd, ips), &
                               TRANSPOSE(trial%dNdXt(1:nns2, 1:nsd, ips)))

        CALL OuterProd_(a=test%dNdXt(1:nns1, ii, ips), &
                        b=trial%dNdXt(1:nns2, ii, ips), &
                        nrow=kk, ncol=ll, ans=Ke11, &
                        scale=real2, anscoeff=math%one)
      ELSE
        CALL OuterProd_(a=test%dNdXt(1:nns1, ii, ips), &
                        b=trial%dNdXt(1:nns2, jj, ips), &
                        nrow=kk, ncol=ll, ans=Ke11, &
                        scale=real3, anscoeff=math%zero)
        CALL OuterProd_(a=test%dNdXt(1:nns1, jj, ips), &
                        b=trial%dNdXt(1:nns2, ii, ips), &
                        nrow=kk, ncol=ll, ans=Ke11, &
                        scale=real1, anscoeff=math%one)
      END IF
      ans(r1:r2, c1:c2) = ans(r1:r2, c1:c2) + Ke11
    END DO
  END DO
END DO

CALL FEVariableDeallocate(lambda0)
END PROCEDURE obj_StiffnessMatrix2_

!----------------------------------------------------------------------------
!                                                            Stiffnessmatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix3
INTEGER(I4B) :: nrow, ncol

nrow = test%nns * test%nsd
ncol = trial%nns * trial%nsd
CALL Reallocate(ans, nrow, ncol)

CALL StiffnessMatrix_(test=test, trial=trial, lambda=lambda, &
                      mu=mu, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_StiffnessMatrix3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix3_
INTEGER(I4B) :: nns1, nns2, nips, ips, nsd, c1, c2, &
                r1, r2, ii, jj, kk, ll
REAL(DFP) :: realval, Ke11(test%nns, trial%nns)
REAL(DFP) :: real1, real2, real3

nns1 = test%nns
nns2 = trial%nns
nips = trial%nips
nsd = trial%nsd
nrow = nns1 * nsd
ncol = nns2 * nsd
ans(1:nrow, 1:ncol) = math%zero

DO ips = 1, nips
  realval = trial%ws(ips) * trial%thickness(ips) * trial%js(ips)
  real1 = mu * realval
  real2 = (lambda + mu) * realval
  real3 = lambda * realval
  c1 = 0
  c2 = 0
  DO jj = 1, nsd
    c1 = c2 + 1
    c2 = jj * nns2
    r1 = 0
    r2 = 0

    DO ii = 1, nsd
      r1 = r2 + 1
      r2 = ii * nns1

      IF (ii .EQ. jj) THEN
        Ke11(1:nns1, 1:nns2) = real1 * MATMUL( &
                               test%dNdXt(1:nns1, 1:nsd, ips), &
                               TRANSPOSE(trial%dNdXt(1:nns2, 1:nsd, ips)))
        CALL OuterProd_(a=test%dNdXt(1:nns1, ii, ips), &
                        b=trial%dNdXt(1:nns2, ii, ips), &
                        nrow=kk, ncol=ll, ans=Ke11, &
                        scale=real2, anscoeff=math%one)
      ELSE
        CALL OuterProd_(a=test%dNdXt(1:nns1, ii, ips), &
                        b=trial%dNdXt(1:nns2, jj, ips), &
                        nrow=kk, ncol=ll, ans=Ke11, &
                        scale=real3, anscoeff=math%zero)

        CALL OuterProd_(a=test%dNdXt(1:nns1, jj, ips), &
                        b=trial%dNdXt(1:nns2, ii, ips), &
                        nrow=kk, ncol=ll, ans=Ke11, &
                        scale=real1, anscoeff=math%one)
      END IF
      ans(r1:r2, c1:c2) = ans(r1:r2, c1:c2) + Ke11(1:nns1, 1:nns2)
    END DO
  END DO
END DO
END PROCEDURE obj_StiffnessMatrix3_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix4
INTEGER(I4B) :: nrow, ncol

nrow = test%nns * test%nsd
ncol = trial%nns * trial%nsd
CALL Reallocate(ans, nrow, ncol)
CALL StiffnessMatrix_(test=test, trial=trial, Cijkl=Cijkl, &
                      ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_StiffnessMatrix4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix4_
REAL(DFP) :: realval
REAL(DFP) :: Ce(test%nsd * test%nsd, trial%nsd * trial%nsd), &
             BMat1(test%nsd * test%nns, test%nsd * test%nsd), &
             BMat2(trial%nsd * trial%nns, trial%nsd * trial%nsd)
INTEGER(I4B) :: nips, nns1, nns2, ii, jj, ips, nsd
INTEGER(I4B) :: indx(3, 3)

nns1 = test%nns
nns2 = trial%nns
nips = trial%nips
nsd = trial%nsd

nrow = nns1 * nsd
ncol = nns2 * nsd
ans(1:nrow, 1:ncol) = 0.0_DFP

SELECT CASE (nsd)
CASE (1)
  indx(1, 1) = 1
CASE (2)
  indx(1:2, 1:2) = RESHAPE([1, 3, 3, 2], [2, 2])
CASE (3)
  indx(1:3, 1:3) = RESHAPE([1, 4, 6, 4, 2, 5, 6, 5, 3], [3, 3])
CASE DEFAULT
END SELECT

BMat1 = 0.0_DFP
BMat2 = 0.0_DFP

DO ips = 1, nips

  realval = trial%ws(ips) * trial%js(ips) * trial%thickness(ips)
  DO jj = 1, nsd
    DO ii = 1, nsd
      Ce((ii - 1) * nsd + 1:ii * nsd, (jj - 1) * nsd + 1:jj * nsd) &
        & = Cijkl(indx(1:nsd, ii), indx(1:nsd, jj))
    END DO
  END DO

  DO ii = 1, nsd
    BMat1((ii - 1) * nns1 + 1:ii * nns1, (ii - 1) * nsd + 1:ii * nsd) = &
      test%dNdXt(1:nns1, 1:nsd, ips)
    BMat2((ii - 1) * nns2 + 1:ii * nns2, (ii - 1) * nsd + 1:ii * nsd) = &
      trial%dNdXt(1:nns2, 1:nsd, ips)
  END DO

  ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) + &
                        realval * MATMUL(MATMUL(BMat1, Ce), TRANSPOSE(BMat2))

END DO
END PROCEDURE obj_StiffnessMatrix4_

!----------------------------------------------------------------------------
!                                                           StiffnessMatrix_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix7_
REAL(DFP) :: realval
REAL(DFP) :: Ce(test%nsd * test%nsd, trial%nsd * trial%nsd), &
             BMat1(test%nsd * test%nns, test%nsd * test%nsd), &
             BMat2(trial%nsd * trial%nns, trial%nsd * trial%nsd)
INTEGER(I4B) :: nips, nns1, nns2, ii, jj, ips, nsd
INTEGER(I4B) :: indx(3, 3)

nns1 = test%nns
nns2 = trial%nns
nips = trial%nips
nsd = trial%nsd

nrow = nns1 * nsd
ncol = nns2 * nsd
ans(1:nrow, 1:ncol) = 0.0_DFP

SELECT CASE (nsd)
CASE (1)
  indx(1, 1) = 1
CASE (2)
  indx(1:2, 1:2) = RESHAPE([1, 3, 3, 2], [2, 2])
CASE (3)
  indx(1:3, 1:3) = RESHAPE([1, 4, 6, 4, 2, 5, 6, 5, 3], [3, 3])
CASE DEFAULT
END SELECT

BMat1 = 0.0_DFP
BMat2 = 0.0_DFP

DO ips = 1, nips

  realval = trial%ws(ips) * trial%js(ips) * trial%thickness(ips)

  DO jj = 1, nsd
    DO ii = 1, nsd
      Ce((ii - 1) * nsd + 1:ii * nsd, (jj - 1) * nsd + 1:jj * nsd) &
        = Cijkl(indx(1:nsd, ii), indx(1:nsd, jj), ips)
    END DO
  END DO

  DO ii = 1, nsd
    BMat1((ii - 1) * nns1 + 1:ii * nns1, (ii - 1) * nsd + 1:ii * nsd) = &
      test%dNdXt(1:nns1, 1:nsd, ips)
    BMat2((ii - 1) * nns2 + 1:ii * nns2, (ii - 1) * nsd + 1:ii * nsd) = &
      trial%dNdXt(1:nns2, 1:nsd, ips)
  END DO

  ans(1:nrow, 1:ncol) = ans(1:nrow, 1:ncol) + &
                        realval * MATMUL(MATMUL(BMat1, Ce), TRANSPOSE(BMat2))

END DO
END PROCEDURE obj_StiffnessMatrix7_

!----------------------------------------------------------------------------
!                                                           StiffnessMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix5
INTEGER(I4B) :: nrow, ncol

nrow = test%nns * test%nsd
ncol = trial%nns * trial%nsd
CALL Reallocate(ans, nrow, ncol)

CALL StiffnessMatrix_(test=test, trial=trial, lambda=lambda, &
                      mu=mu, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_StiffnessMatrix5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix5_
REAL(DFP), ALLOCATABLE :: tempMat(:, :)

CALL Reallocate(tempMat, test%nns, trial%nns)
CALL StiffnessMatrix_(test=test, trial=trial, lambda=lambda, mu=mu, &
                      tempMat=tempMat, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE obj_StiffnessMatrix5_

!----------------------------------------------------------------------------
!                                                           StiffnessMatrix_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StiffnessMatrix6_
REAL(DFP) :: real1, real2, real3, realval
INTEGER(I4B) :: c1, c2, ii, jj, &
                r1, r2, ips, kk, ll

nrow = test%nns * test%nsd
ncol = trial%nns * trial%nsd
ans(1:nrow, 1:ncol) = math%zero

DO ips = 1, trial%nips
  realval = trial%ws(ips) * trial%js(ips) * trial%thickness(ips)
  real1 = mu(ips) * realval
  real2 = (lambda(ips) + mu(ips)) * realval
  real3 = lambda(ips) * realval
  c1 = 0
  c2 = 0
  DO jj = 1, trial%nsd
    c1 = c2 + 1
    c2 = jj * trial%nns
    r1 = 0
    r2 = 0
    DO ii = 1, test%nsd
      r1 = r2 + 1
      r2 = ii * test%nns
      IF (ii .EQ. jj) THEN
        tempMat(1:test%nns, 1:trial%nns) = real1 * MATMUL( &
                  test%dNdXt(1:test%nns, 1:test%nsd, ips), &
                  TRANSPOSE(trial%dNdXt(1:trial%nns, 1:trial%nsd, ips)))

        CALL OuterProd_(a=test%dNdXt(1:test%nns, ii, ips), &
                        b=trial%dNdXt(1:trial%nns, ii, ips), &
                        nrow=kk, ncol=ll, ans=tempMat, &
                        scale=real2, anscoeff=math%one)
      ELSE
        CALL OuterProd_(a=test%dNdXt(1:test%nns, ii, ips), &
                        b=trial%dNdXt(1:trial%nns, jj, ips), &
                        nrow=kk, ncol=ll, ans=tempMat, &
                        scale=real3, anscoeff=math%zero)

        CALL OuterProd_(a=test%dNdXt(1:test%nns, jj, ips), &
                        b=trial%dNdXt(1:trial%nns, ii, ips), &
                        nrow=kk, ncol=ll, ans=tempMat, &
                        scale=real1, anscoeff=math%one)
      END IF
      ans(r1:r2, c1:c2) = ans(r1:r2, c1:c2) &
                          + tempMat(1:test%nns, 1:trial%nns)
    END DO
  END DO
END DO
END PROCEDURE obj_StiffnessMatrix6_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

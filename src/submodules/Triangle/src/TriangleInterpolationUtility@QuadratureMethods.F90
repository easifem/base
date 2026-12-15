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

SUBMODULE(TriangleInterpolationUtility) QuadratureMethods
USE BaseType, ONLY: TypeQuadratureOpt
USE MappingUtility, ONLY: FromSquare2Triangle_, FromTriangle2Triangle_, &
                          FromUnitTriangle2Triangle_, JacobianTriangle
USE QuadrangleInterpolationUtility, ONLY: QuadraturePoint_Quadrangle_
USE StringUtility, ONLY: UpperCase
USE Triangle_QuadraturePoint_Solin, ONLY: QuadratureNumberTriangleSolin, &
                                          QuadraturePointTriangleSolin, &
                                          QuadraturePointTriangleSolin_

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "TriangleInterpolationUtility@QuadratureMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadratureNumber_Triangle
LOGICAL(LGT) :: isok

ans = QuadratureNumberTriangleSolin(order=order)

isok = ans .LE. 0
IF (isok) THEN
  ans = TensorNipsY(order)
  ans = ans * (ans + 1)
END IF
END PROCEDURE QuadratureNumber_Triangle

!----------------------------------------------------------------------------
!                                            TensorQuadraturePoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Triangle1
INTEGER(I4B) :: nipsx(1), nipsy(1), nrow, ncol
LOGICAL(LGT) :: isok

nipsy(1) = TensorNipsY(order)
nipsx(1) = nipsy(1) + 1

nrow = 2_I4B
isok = PRESENT(xij)
IF (isok) nrow = MAX(SIZE(xij, 1), 2_I4B)

nrow = nrow + 1_I4B
ncol = nipsx(1) * nipsy(1)

ALLOCATE (ans(nrow, ncol))

CALL TensorQuadraturePoint_Triangle2_( &
  nipsx=nipsx, nipsy=nipsy, quadType=quadType, refTriangle=refTriangle, &
  xij=xij, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE TensorQuadraturePoint_Triangle1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Triangle1_
INTEGER(I4B) :: nipsx(1), nipsy(1)

nipsy(1) = TensorNipsY(order)
nipsx(1) = nipsy(1) + 1

CALL TensorQuadraturePoint_Triangle2_( &
  nipsx=nipsx, nipsy=nipsy, quadType=quadType, refTriangle=refTriangle, &
  xij=xij, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE TensorQuadraturePoint_Triangle1_

!----------------------------------------------------------------------------
!                                           TensorQuadraturePoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Triangle2
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: isok

nrow = 2_I4B
isok = PRESENT(xij)
IF (isok) nrow = MAX(SIZE(xij, 1), 2_I4B)

nrow = nrow + 1_I4B
ncol = nipsx(1) * nipsy(1)

ALLOCATE (ans(nrow, ncol))

CALL TensorQuadraturePoint_Triangle2_( &
  nipsx=nipsx, nipsy=nipsy, quadType=quadType, refTriangle=refTriangle, &
  xij=xij, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE TensorQuadraturePoint_Triangle2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorQuadraturePoint_Triangle2_
INTEGER(I4B) :: nsd, ii, jj
REAL(DFP) :: temp(2, nipsx(1) * nipsy(1)), areal
REAL(DFP), PARAMETER :: oneby8 = 1.0_DFP / 8.0_DFP
LOGICAL(LGT) :: isok
CHARACTER(1) :: astr

nsd = 2_I4B
isok = PRESENT(xij)
IF (isok) nsd = MAX(SIZE(xij, 1), 2_I4B)

nrow = nsd + 1_I4B
ncol = nipsx(1) * nipsy(1)

CALL QuadraturePoint_Quadrangle_( &
  nipsx=nipsx, nipsy=nipsy, &
  quadType1=TypeQuadratureOpt%GaussLegendreLobatto, &
  quadType2=TypeQuadratureOpt%GaussJacobiRadauLeft, &
  refQuadrangle="BIUNIT", alpha2=1.0_DFP, beta2=0.0_DFP, &
  ans=ans, nrow=ii, ncol=jj)

! temp_t(1:2, :) = FromBiUnitSqr2UnitTriangle(xin=temp_q(1:2, :))
CALL FromSquare2Triangle_(xin=ans(1:2, :), ans=ans, nrow=ii, ncol=jj, &
                          from="BIUNIT", to="UNIT")

! the weights are in row 3; in 3D, the mapping below writes z in that row
DO CONCURRENT(ii=1:ncol)
  ans(nrow, ii) = ans(3, ii) * oneby8
END DO

IF (PRESENT(xij)) THEN
  ! copy the points, because the mapping must not read and write ans
  temp = ans(1:2, 1:ncol)

  CALL FromUnitTriangle2Triangle_( &
    xin=temp, x1=xij(:, 1), x2=xij(:, 2), x3=xij(:, 3), ans=ans, &
    nrow=ii, ncol=jj)

  areal = JacobianTriangle(from="UNIT", to="TRIANGLE", xij=xij)

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

  RETURN
END IF

astr = UpperCase(refTriangle(1:1))

IF (astr .EQ. "B") THEN
  CALL FromTriangle2Triangle_(xin=ans(1:2, :), ans=ans, nrow=ii, &
                              ncol=jj, from="UNIT", to="BIUNIT")

  areal = JacobianTriangle(from="UNIT", to="BIUNIT")

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

  RETURN
END IF
END PROCEDURE TensorQuadraturePoint_Triangle2_

!----------------------------------------------------------------------------
!                                                 QuadraturePoint_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Triangle1
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: abool

! this includes the tensor-product rule, used if Solin has no rule
ncol = QuadratureNumber_Triangle(order=order, quadType=quadType)

nrow = 2_I4B
abool = PRESENT(xij)
IF (abool) nrow = SIZE(xij, 1)
nrow = nrow + 1

ALLOCATE (ans(nrow, ncol))

CALL QuadraturePoint_Triangle1_( &
  order=order, quadType=quadType, refTriangle=refTriangle, xij=xij, &
  ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Triangle1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Triangle1_
INTEGER(I4B) :: nips(1)

nips(1) = QuadratureNumberTriangleSolin(order=order)

IF (nips(1) .LE. 0) THEN
  CALL TensorQuadraturepoint_Triangle_( &
    order=order, quadtype=quadtype, reftriangle=reftriangle, xij=xij, &
    ans=ans, nrow=nrow, ncol=ncol)
  RETURN
END IF

CALL QuadraturePoint_Triangle2_( &
  nips=nips, quadType=quadType, refTriangle=refTriangle, xij=xij, ans=ans, &
  nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Triangle1_

!----------------------------------------------------------------------------
!                                                   QuadraturePoint_Triangle2
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Triangle2
INTEGER(I4B) :: nrow, ncol
LOGICAL(LGT) :: abool

nrow = 2_I4B
abool = PRESENT(xij)
IF (abool) nrow = SIZE(xij, 1)

nrow = nrow + 1
ncol = nips(1)

ALLOCATE (ans(nrow, ncol))

CALL QuadraturePoint_Triangle2_( &
  nips=nips, quadType=quadType, refTriangle=refTriangle, xij=xij, ans=ans, &
  nrow=nrow, ncol=ncol)
END PROCEDURE QuadraturePoint_Triangle2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE QuadraturePoint_Triangle2_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "QuadraturePoint_Triangle2_()"
#endif

INTEGER(I4B) :: nsd, ii, jj
LOGICAL(LGT) :: isok
REAL(DFP) :: temp(2, nips(1)), areal
CHARACTER(1) :: astr

nrow = 0
ncol = 0

ii = QuadratureNumberTriangleSolin(order=20)

#ifdef DEBUG_VER
isok = nips(1) .LE. ii
CALL AssertError1(isok, myName, modName, __LINE__, &
  "This routine should be called for economical quadrature points only,&
  &otherwise call QuadraturePoint_Triangle1()")
#endif

nsd = 2_I4B
isok = PRESENT(xij)
IF (isok) nsd = SIZE(xij, 1)

nrow = nsd + 1
ncol = nips(1)

CALL QuadraturePointTriangleSolin_(nips=nips, ans=ans, nrow=ii, ncol=jj)

IF (isok) THEN
  areal = JacobianTriangle(from="UNIT", to="TRIANGLE", xij=xij)

  ! the weights are in row 3; in 3D, the mapping below writes z in that row
  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(3, ii) * areal
  END DO

  ! copy the points, because the mapping must not read and write ans
  temp = ans(1:2, 1:ncol)

  CALL FromTriangle2Triangle_(xin=temp, x1=xij(1:nsd, 1), &
                              x2=xij(1:nsd, 2), x3=xij(1:nsd, 3), ans=ans, &
                              from="U", to="T", nrow=ii, ncol=jj)

  RETURN

END IF

astr = UpperCase(reftriangle(1:1))
isok = astr .EQ. "B"

IF (isok) THEN
  CALL FromTriangle2Triangle_(xin=ans(1:2, 1:ncol), ans=ans, &
                              from="U", to="B", nrow=ii, ncol=jj)

  areal = JacobianTriangle(from="UNIT", to="BIUNIT")

  DO CONCURRENT(ii=1:ncol)
    ans(nrow, ii) = ans(nrow, ii) * areal
  END DO

  RETURN
END IF
END PROCEDURE QuadraturePoint_Triangle2_

!----------------------------------------------------------------------------
!                                                                TensorNipsY
!----------------------------------------------------------------------------

!> Number of points in y of the tensor product rule of degree `order`.
!
! The rule has n points in y and n + 1 points in x. The Gauss-Jacobi-Radau
! rule in y is exact to degree 2n - 2, and the Gauss-Lobatto rule in x to
! degree 2n - 1.

PURE FUNCTION TensorNipsY(order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! polynomial degree of the integrand
  INTEGER(I4B) :: ans
  !! number of points in y

  ans = 1_I4B + (order + 1_I4B) / 2_I4B
END FUNCTION TensorNipsY

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE QuadratureMethods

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

SUBMODULE(MappingUtility) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: LGT
USE ReferenceHexahedron_Method, ONLY: Volume3D_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceQuadrangle_Method, ONLY: Area2D_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: Area3D_Quadrangle
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: Volume3D_Tetrahedron
USE ReferenceTriangle_Method, ONLY: TriangleArea2D => Area2D_Triangle
USE ReferenceTriangle_Method, ONLY: TriangleArea3D => Area3D_Triangle
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

REAL(DFP), PARAMETER :: collapse_tol = 100.0_DFP * EPSILON(1.0_DFP)
!! tolerance of the collapsed points of the triangle and the tetrahedron

CONTAINS

!----------------------------------------------------------------------------
!                                                     FromSegment2BiunitLine
!----------------------------------------------------------------------------

MODULE PROCEDURE FromSegment2BiunitLine1
ans = (math%two * xin - (x1 + x2)) / (x2 - x1)
END PROCEDURE FromSegment2BiunitLine1

!----------------------------------------------------------------------------
!                                                    FromSegment2BiunitLine_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromSegment2BiunitLine1_
tsize = SIZE(xin)
ans(1:tsize) = (math%two * xin(1:tsize) - (x1 + x2)) / (x2 - x1)
END PROCEDURE FromSegment2BiunitLine1_

!----------------------------------------------------------------------------
!                                                     FromBiunitLine2Segment
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiunitLine2Segment1
ans = math%half * (x1 + x2) + math%half * (x2 - x1) * xin
END PROCEDURE FromBiunitLine2Segment1

!----------------------------------------------------------------------------
!                                                    FromBiunitLine2Segment_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiunitLine2Segment1_
tsize = SIZE(xin)
ans(1:tsize) = math%half * (x1 + x2) + math%half * (x2 - x1) * xin
END PROCEDURE FromBiunitLine2Segment1_

!----------------------------------------------------------------------------
!                                                     FromBiunitLine2Segment
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiunitLine2Segment2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(xin)
  ans(:, ii) = math%half * (x1 + x2) + math%half * (x2 - x1) * xin(ii)
END DO
END PROCEDURE FromBiunitLine2Segment2

!----------------------------------------------------------------------------
!                                                    FromBiunitLine2Segment_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiunitLine2Segment2_
INTEGER(I4B) :: ii
nrow = SIZE(x1)
ncol = SIZE(xin)
DO ii = 1, ncol
  ans(1:nrow, ii) = math%half * (x1 + x2) + math%half * (x2 - x1) * xin(ii)
END DO
END PROCEDURE FromBiunitLine2Segment2_

!----------------------------------------------------------------------------
!                                                    FromBiUnitLine2UnitLine
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitLine2UnitLine
INTEGER(I4B) :: tsize
CALL FromBiUnitLine2UnitLine_(xin=xin, ans=ans, tsize=tsize)
END PROCEDURE FromBiUnitLine2UnitLine

!----------------------------------------------------------------------------
!                                                   FromBiUnitLine2UnitLine_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitLine2UnitLine_
tsize = SIZE(xin)
ans(1:tsize) = math%half * (math%one + xin(1:tsize))
END PROCEDURE FromBiUnitLine2UnitLine_

!----------------------------------------------------------------------------
!                                                   FromUnitLine2BiUnitLine
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitLine2BiUnitLine
INTEGER(I4B) :: tsize
CALL FromUnitLine2BiUnitLine_(xin=xin, ans=ans, tsize=tsize)
END PROCEDURE FromUnitLine2BiUnitLine

!----------------------------------------------------------------------------
!                                                   FromUnitLine2BiUnitLine_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitLine2BiUnitLine_
tsize = SIZE(xin)
ans(1:tsize) = math%two * xin(1:tsize) - math%one
END PROCEDURE FromUnitLine2BiUnitLine_

!----------------------------------------------------------------------------
!                                                             FromLine2Line_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromLine2Line_
CHARACTER(2) :: acase
INTEGER(I4B) :: ii, n

acase(1:1) = UpperCase(from(1:1))
acase(2:2) = UpperCase(to(1:1))
n = SIZE(xin)

SELECT CASE (acase)

CASE ("BU")

  DO CONCURRENT(ii=1:n)
    ans(ii) = math%half * (math%one + xin(ii))
  END DO

CASE ("BB", "UU")

  DO CONCURRENT(ii=1:n)
    ans(ii) = xin(ii)
  END DO

CASE ("UB")

  DO CONCURRENT(ii=1:n)
    ans(ii) = math%two * xin(ii) - math%one
  END DO

CASE DEFAULT

  ! unsupported names: nothing is written
  n = 0

END SELECT

IF (PRESENT(tsize)) tsize = n
END PROCEDURE FromLine2Line_

!----------------------------------------------------------------------------
!                                                  FromUnitTriangle2Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTriangle2Triangle1
INTEGER(I4B) :: ii
DO ii = 1, SIZE(ans, 2)
  ans(:, ii) = x1 + (x2 - x1) * xin(1, ii) + (x3 - x1) * xin(2, ii)
END DO
END PROCEDURE FromUnitTriangle2Triangle1

!----------------------------------------------------------------------------
!                                                  FromUnitTriangle2Triangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTriangle2Triangle1_
INTEGER(I4B) :: jj
REAL(DFP) :: xi, eta

nrow = SIZE(x1)
ncol = SIZE(xin, 2)

! read the point before ans is written, callers can map in place
DO jj = 1, ncol
  xi = xin(1, jj)
  eta = xin(2, jj)
  ans(1:nrow, jj) = x1 + (x2 - x1) * xi + (x3 - x1) * eta
END DO
END PROCEDURE FromUnitTriangle2Triangle1_

!----------------------------------------------------------------------------
!                                        FromBiUnitQuadrangle2UnitQuadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitQuadrangle2UnitQuadrangle1
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitQuadrangle2UnitQuadrangle1_(xin=xin, ans=ans, nrow=nrow, &
                                           ncol=ncol)
END PROCEDURE FromBiUnitQuadrangle2UnitQuadrangle1

!----------------------------------------------------------------------------
!                                       FromBiUnitQuadrangle2UnitQuadrangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitQuadrangle2UnitQuadrangle1_
REAL(DFP), PARAMETER :: azero = 0.0_DFP, aone = math%one
REAL(DFP), PARAMETER :: x1(2) = [azero, azero], x2(2) = [aone, azero], &
                        x3(2) = [aone, aone], x4(2) = [azero, aone]
CALL FromBiUnitQuadrangle2Quadrangle_(xin=xin, x1=x1, x2=x2, x3=x3, x4=x4, &
                                      ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE FromBiUnitQuadrangle2UnitQuadrangle1_

!----------------------------------------------------------------------------
!                                        FromUnitQuadrangle2BiUnitQuadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitQuadrangle2BiUnitQuadrangle1
INTEGER(I4B) :: nrow, ncol
CALL FromUnitQuadrangle2BiUnitQuadrangle1_(xin=xin, ans=ans, nrow=nrow, &
                                           ncol=ncol)
END PROCEDURE FromUnitQuadrangle2BiUnitQuadrangle1

!----------------------------------------------------------------------------
!                                       FromUnitQuadrangle2BiUnitQuadrangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitQuadrangle2BiUnitQuadrangle1_
INTEGER(I4B) :: ii, jj

! xin can have extra rows, such as quadrature weights; skip them
nrow = 2
ncol = SIZE(xin, 2)

DO jj = 1, ncol
  DO ii = 1, nrow
    ans(ii, jj) = math%two * xin(ii, jj) - math%one
  END DO
END DO
END PROCEDURE FromUnitQuadrangle2BiUnitQuadrangle1_

!----------------------------------------------------------------------------
!                                           FromBiUnitQuadrangle2Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitQuadrangle2Quadrangle1
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitQuadrangle2Quadrangle1_(xin=xin, ans=ans, x1=x1, x2=x2, &
                                       x3=x3, x4=x4, nrow=nrow, ncol=ncol)
END PROCEDURE FromBiUnitQuadrangle2Quadrangle1

!----------------------------------------------------------------------------
!                                           FromBiUnitQuadrangle2Quadrangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitQuadrangle2Quadrangle1_
INTEGER(I4B) :: ii
REAL(DFP) :: xi, eta, p1, p2, p3, p4

! ans(SIZE(x1), SIZE(xin, 2))
nrow = SIZE(x1)
ncol = SIZE(xin, 2)

DO ii = 1, ncol
  xi = xin(1, ii)
  eta = xin(2, ii)
  p1 = 0.25_DFP * (math%one - xi) * (math%one - eta)
  p2 = 0.25_DFP * (math%one + xi) * (math%one - eta)
  p3 = 0.25_DFP * (math%one + xi) * (math%one + eta)
  p4 = 0.25_DFP * (math%one - xi) * (math%one + eta)
  ans(1:nrow, ii) = x1 * p1 + x2 * p2 + x3 * p3 + x4 * p4
END DO
END PROCEDURE FromBiUnitQuadrangle2Quadrangle1_

!----------------------------------------------------------------------------
!                                           FromBiUnitHexahedron2Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2Hexahedron1
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitHexahedron2Hexahedron1_(xin, x1, x2, x3, x4, x5, x6, x7, x8, &
                                       ans, nrow, ncol)

END PROCEDURE FromBiUnitHexahedron2Hexahedron1

!----------------------------------------------------------------------------
!                                           FromBiUnitHexahedron2Hexahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2Hexahedron1_
INTEGER(I4B) :: ii
REAL(DFP) :: xi, eta, p1, p2, p3, p4, p5, p6, p7, p8, zeta
REAL(DFP), PARAMETER :: one = math%one, p125 = 0.125_DFP

nrow = SIZE(x1)
ncol = SIZE(xin, 2)

DO ii = 1, ncol
  xi = xin(1, ii)
  eta = xin(2, ii)
  zeta = xin(3, ii)
  p1 = p125 * (one - xi) * (one - eta) * (one - zeta)
  p2 = p125 * (one + xi) * (one - eta) * (one - zeta)
  p3 = p125 * (one + xi) * (one + eta) * (one - zeta)
  p4 = p125 * (one - xi) * (one + eta) * (one - zeta)
  p5 = p125 * (one - xi) * (one - eta) * (one + zeta)
  p6 = p125 * (one + xi) * (one - eta) * (one + zeta)
  p7 = p125 * (one + xi) * (one + eta) * (one + zeta)
  p8 = p125 * (one - xi) * (one + eta) * (one + zeta)
  ans(1:nrow, ii) = x1 * p1 + x2 * p2 + x3 * p3 + x4 * p4 + &
                    x5 * p5 + x6 * p6 + x7 * p7 + x8 * p8
END DO
END PROCEDURE FromBiUnitHexahedron2Hexahedron1_

!----------------------------------------------------------------------------
!                                       FromBiUnitHexahedron2UnitHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2UnitHexahedron1
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitHexahedron2UnitHexahedron1_(xin, ans, nrow, ncol)
END PROCEDURE FromBiUnitHexahedron2UnitHexahedron1

!----------------------------------------------------------------------------
!                                       FromBiUnitHexahedron2UnitHexahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2UnitHexahedron1_
INTEGER(I4B), PARAMETER :: three = 3, eight = 8
REAL(DFP) :: xij(three, eight)

xij = RefCoord_Hexahedron(refHexahedron="UNIT")

CALL FromBiUnitHexahedron2Hexahedron_( &
  xin=xin, x1=xij(:, 1), x2=xij(:, 2), &
  x3=xij(:, 3), x4=xij(:, 4), x5=xij(:, 5), x6=xij(:, 6), x7=xij(:, 7), &
  x8=xij(:, 8), ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE FromBiUnitHexahedron2UnitHexahedron1_

!----------------------------------------------------------------------------
!                                        FromUnitHexahedron2BiUnitHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitHexahedron2BiUnitHexahedron1
INTEGER(I4B) :: nrow, ncol
CALL FromUnitHexahedron2BiUnitHexahedron1_(xin, ans, nrow, ncol)
END PROCEDURE FromUnitHexahedron2BiUnitHexahedron1

!----------------------------------------------------------------------------
!                                       FromUnitHexahedron2BiUnitHexahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitHexahedron2BiUnitHexahedron1_
INTEGER(I4B), PARAMETER :: three = 3, eight = 8
INTEGER(I4B) :: ii
REAL(DFP) :: xi, eta, p1, p2, p3, p4, p5, p6, p7, p8, zeta
REAL(DFP), PARAMETER :: one = math%one, p125 = 0.125_DFP
REAL(DFP) :: x(three, eight)

x = RefCoord_Hexahedron(refHexahedron="BIUNIT")

nrow = three
ncol = SIZE(xin, 2)

DO ii = 1, ncol
  xi = xin(1, ii)
  eta = xin(2, ii)
  zeta = xin(3, ii)
  p1 = (one - xi) * (one - eta) * (one - zeta)
  p2 = (xi) * (one - eta) * (one - zeta)
  p3 = (xi) * (eta) * (one - zeta)
  p4 = (one - xi) * (eta) * (one - zeta)
  p5 = (one - xi) * (one - eta) * (zeta)
  p6 = (xi) * (one - eta) * (zeta)
  p7 = (xi) * (eta) * (zeta)
  p8 = (one - xi) * (eta) * (zeta)
  ans(1:nrow, ii) = x(1:nrow, 1) * p1 &
                    + x(1:nrow, 2) * p2 &
                    + x(1:nrow, 3) * p3 &
                    + x(1:nrow, 4) * p4 &
                    + x(1:nrow, 5) * p5 &
                    + x(1:nrow, 6) * p6 &
                    + x(1:nrow, 7) * p7 &
                    + x(1:nrow, 8) * p8
END DO
END PROCEDURE FromUnitHexahedron2BiUnitHexahedron1_

!----------------------------------------------------------------------------
!                                                     FromTriangle2Square_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromTriangle2Square_
CHARACTER(2) :: acase
INTEGER(I4B) :: jj, m, n
REAL(DFP) :: x, y, beta

acase(1:1) = UpperCase(from(1:1))
acase(2:2) = UpperCase(to(1:1))

m = 2
n = SIZE(xin, 2)

! the top vertex of the triangle is collapsed onto the edge y = 1 of
! the square; there the formula divides by zero, so x = -1 is used
SELECT CASE (acase)

CASE ("BB")

  DO jj = 1, n
    x = xin(1, jj)
    y = xin(2, jj)
    beta = math%one - y
    IF (beta .LE. collapse_tol) THEN
      ans(1, jj) = -math%one
    ELSE
      ans(1, jj) = (math%one + math%two * x + y) / beta
    END IF
    ans(2, jj) = y
  END DO

CASE ("UB")

  DO jj = 1, n
    x = xin(1, jj)
    y = xin(2, jj)
    beta = math%one - y
    IF (beta .LE. collapse_tol) THEN
      ans(1, jj) = -math%one
    ELSE
      ans(1, jj) = (math%two * x + y - math%one) / beta
    END IF
    ans(2, jj) = math%two * y - math%one
  END DO

CASE DEFAULT

  ! unsupported names: nothing is written
  m = 0
  n = 0

END SELECT

IF (PRESENT(nrow)) nrow = m
IF (PRESENT(ncol)) ncol = n
END PROCEDURE FromTriangle2Square_

!----------------------------------------------------------------------------
!                                             FromBiUnitTriangle2BiUnitSqr
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTriangle2BiUnitSqr
CALL FromTriangle2Square_(xin=xin, ans=ans, from="B", to="B")
END PROCEDURE FromBiUnitTriangle2BiUnitSqr

!----------------------------------------------------------------------------
!                                                 FromUnitTriangle2BiUnitSqr
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTriangle2BiUnitSqr
CALL FromTriangle2Square_(xin=xin, ans=ans, from="U", to="B")
END PROCEDURE FromUnitTriangle2BiUnitSqr

!----------------------------------------------------------------------------
!                                                     FromSquare2Triangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromSquare2Triangle_
REAL(DFP) :: rr(4)
INTEGER(I4B) :: ii
CHARACTER(2) :: acase

acase(1:1) = UpperCase(from(1:1))
acase(2:2) = UpperCase(to(1:1))

nrow = 2
ncol = SIZE(xin, 2)

SELECT CASE (acase)

CASE ("BB")

  DO ii = 1, ncol

    rr(1) = xin(2, ii)
    rr(2) = xin(1, ii)
    rr(3) = math%half * (math%one + rr(2))
    rr(4) = math%one - rr(1)
    rr(2) = rr(3) * rr(4) - math%one

    ans(1, ii) = rr(2)
    ans(2, ii) = rr(1)

  END DO

CASE ("BU")

  DO ii = 1, ncol
    rr(1) = xin(1, ii)
    rr(2) = xin(2, ii)
    rr(3) = 0.25_DFP * (math%one + rr(1))
    rr(4) = math%one - rr(2)
    rr(1) = rr(3) * rr(4)
    rr(3) = math%half * (rr(2) + math%one)

    ans(1, ii) = rr(1)
    ans(2, ii) = rr(3)
  END DO

CASE DEFAULT

  ! unsupported names: nothing is written
  nrow = 0
  ncol = 0

END SELECT
END PROCEDURE FromSquare2Triangle_

!----------------------------------------------------------------------------
!                                             FromBiUnitSqr2BiUnitTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitSqr2BiUnitTriangle
INTEGER(I4B) :: nrow, ncol
CALL FromSquare2Triangle_(xin=xin, ans=ans, from="B", to="B", nrow=nrow, &
                          ncol=ncol)
END PROCEDURE FromBiUnitSqr2BiUnitTriangle

!----------------------------------------------------------------------------
!                                                 FromBiUnitSqr2UnitTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitSqr2UnitTriangle
INTEGER(I4B) :: nrow, ncol
CALL FromSquare2Triangle_(xin=xin, ans=ans, from="B", to="U", nrow=nrow, &
                          ncol=ncol)
END PROCEDURE FromBiUnitSqr2UnitTriangle

!----------------------------------------------------------------------------
!                                               BarycentricCoordUnitTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordUnitTriangle
CALL BaryCentricCoordTriangle_(xin, "U", ans)
END PROCEDURE BarycentricCoordUnitTriangle

!----------------------------------------------------------------------------
!                                             BarycentricCoordBiUnitTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordBiUnitTriangle
CALL BaryCentricCoordTriangle_(xin, "B", ans)
END PROCEDURE BarycentricCoordBiUnitTriangle

!----------------------------------------------------------------------------
!                                                   BarycentricCoordTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordTriangle
! the result for unsupported names
ans = math%zero
CALL BaryCentricCoordTriangle_(xin, refTriangle, ans)
END PROCEDURE BarycentricCoordTriangle

!----------------------------------------------------------------------------
!                                                  BarycentricCoordTriangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordTriangle_
INTEGER(I4B) :: m, n

m = 3
n = SIZE(xin, 2)

SELECT CASE (UpperCase(refTriangle(1:1)))
CASE ("B")
  ans(1, 1:n) = -math%half * (xin(1, :) + xin(2, :))
  ans(2, 1:n) = math%half * (math%one + xin(1, :))
  ans(3, 1:n) = math%half * (math%one + xin(2, :))

CASE ("U")
  ans(1, 1:n) = math%one - xin(1, :) - xin(2, :)
  ans(2, 1:n) = xin(1, :)
  ans(3, 1:n) = xin(2, :)

CASE DEFAULT

  ! unsupported names: nothing is written
  m = 0
  n = 0

END SELECT

IF (PRESENT(nrow)) nrow = m
IF (PRESENT(ncol)) ncol = n
END PROCEDURE BarycentricCoordTriangle_

!----------------------------------------------------------------------------
!                                                   FromTriangle2Triangle_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromTriangle2Triangle_
CHARACTER(2) :: acase
INTEGER(I4B) :: ii, jj
REAL(DFP) :: xi, eta
LOGICAL(LGT) :: isok

! xin can have extra rows, such as quadrature weights; skip them
nrow = 2
ncol = SIZE(xin, 2)

acase(1:1) = Uppercase(from(1:1))
acase(2:2) = Uppercase(to(1:1))

isok = PRESENT(x1) .AND. PRESENT(x2) .AND. PRESENT(x3)

SELECT CASE (acase)

CASE ("BU")

  DO CONCURRENT(ii=1:nrow, jj=1:ncol)
    ans(ii, jj) = math%half * (math%one + xin(ii, jj))
  END DO

CASE ("UB")

  DO CONCURRENT(ii=1:nrow, jj=1:ncol)
    ans(ii, jj) = -math%one + math%two * xin(ii, jj)
  END DO

CASE ("BB", "UU")

  DO CONCURRENT(ii=1:nrow, jj=1:ncol)
    ans(ii, jj) = xin(ii, jj)
  END DO

CASE ("UT")

  IF (.NOT. isok) THEN
    nrow = 0
    ncol = 0
    RETURN
  END IF

  nrow = SIZE(x1)

  ! read the point before ans is written, callers can map in place
  DO jj = 1, ncol
    xi = xin(1, jj)
    eta = xin(2, jj)
    ans(1:nrow, jj) = x1 + (x2 - x1) * xi + (x3 - x1) * eta
  END DO

CASE ("BT")

  IF (.NOT. isok) THEN
    nrow = 0
    ncol = 0
    RETURN
  END IF

  nrow = SIZE(x1)

  ! the unit coordinates are (1 + xin) / 2
  ! read the point before ans is written, callers can map in place
  DO jj = 1, ncol
    xi = math%half * (math%one + xin(1, jj))
    eta = math%half * (math%one + xin(2, jj))
    ans(1:nrow, jj) = x1 + (x2 - x1) * xi + (x3 - x1) * eta
  END DO

CASE DEFAULT

  ! unsupported names: nothing is written
  nrow = 0
  ncol = 0

END SELECT
END PROCEDURE FromTriangle2Triangle_

!----------------------------------------------------------------------------
!                                            FromBiUnitTriangle2UnitTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTriangle2UnitTriangle
INTEGER(I4B) :: nrow, ncol
CALL FromTriangle2Triangle_(xin=xin, ans=ans, from="B", to="U", nrow=nrow, &
                            ncol=ncol)
END PROCEDURE FromBiUnitTriangle2UnitTriangle

!----------------------------------------------------------------------------
!                                            FromUnitTriangle2BiUnitTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTriangle2BiUnitTriangle
INTEGER(I4B) :: nrow, ncol
CALL FromTriangle2Triangle_(xin=xin, ans=ans, from="U", to="B", nrow=nrow, &
                            ncol=ncol)
END PROCEDURE FromUnitTriangle2BiUnitTriangle

!----------------------------------------------------------------------------
!                                     FromBiUnitTetrahedron2UnitTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTetrahedron2UnitTetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitTetrahedron2UnitTetrahedron_(xin, ans, nrow, ncol)
END PROCEDURE FromBiUnitTetrahedron2UnitTetrahedron

!----------------------------------------------------------------------------
!                                     FromBiUnitTetrahedron2UnitTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTetrahedron2UnitTetrahedron_
INTEGER(I4B) :: ii, jj
REAL(DFP), PARAMETER :: half = math%half, one = math%one

nrow = 3
ncol = SIZE(xin, 2)

DO CONCURRENT(ii=1:nrow, jj=1:ncol)
  ans(ii, jj) = half * (one + xin(ii, jj))
END DO

END PROCEDURE FromBiUnitTetrahedron2UnitTetrahedron_

!----------------------------------------------------------------------------
!                                      FromUnitTetrahedron2BiUnitTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTetrahedron2BiUnitTetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FromUnitTetrahedron2BiUnitTetrahedron_(xin, ans, nrow, ncol)
END PROCEDURE FromUnitTetrahedron2BiUnitTetrahedron

!----------------------------------------------------------------------------
!                                     FromUnitTetrahedron2BiUnitTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTetrahedron2BiUnitTetrahedron_
REAL(DFP), PARAMETER :: minus_one = -math%one, two = math%two
INTEGER(I4B) :: ii, jj

nrow = 3
ncol = SIZE(xin, 2)

DO CONCURRENT(ii=1:nrow, jj=1:ncol)
  ans(ii, jj) = minus_one + two * xin(ii, jj)
END DO

END PROCEDURE FromUnitTetrahedron2BiUnitTetrahedron_

!----------------------------------------------------------------------------
!                                         FromBiUnitTetrahedron2Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTetrahedron2Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitTetrahedron2Tetrahedron_(xin=xin, ans=ans, x1=x1, x2=x2, &
                                        x3=x3, x4=x4, nrow=nrow, ncol=ncol)
END PROCEDURE FromBiUnitTetrahedron2Tetrahedron

!----------------------------------------------------------------------------
!                                         FromBiUnitTetrahedron2Tetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTetrahedron2Tetrahedron_
INTEGER(I4B) :: ii
REAL(DFP) :: rr(4)

nrow = SIZE(x1)
ncol = SIZE(xin, 2)

DO ii = 1, ncol
  rr(1) = -math%half * (math%one + xin(1, ii) + xin(2, ii) + xin(3, ii))
  rr(2) = math%half * (math%one + xin(1, ii))
  rr(3) = math%half * (math%one + xin(2, ii))
  rr(4) = math%half * (math%one + xin(3, ii))

  ans(1:nrow, ii) = rr(1) * x1(1:nrow) &
                    + rr(2) * x2(1:nrow) &
                    + rr(3) * x3(1:nrow) &
                    + rr(4) * x4(1:nrow)
END DO
END PROCEDURE FromBiUnitTetrahedron2Tetrahedron_

!----------------------------------------------------------------------------
!                                            FromUnitTetrahedron2Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTetrahedron2Tetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FromUnitTetrahedron2Tetrahedron_(xin=xin, ans=ans, x1=x1, x2=x2, &
                                      x3=x3, x4=x4, nrow=nrow, ncol=ncol)
END PROCEDURE FromUnitTetrahedron2Tetrahedron

!----------------------------------------------------------------------------
!                                           FromUnitTetrahedron2Tetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTetrahedron2Tetrahedron_
INTEGER(I4B) :: ii
REAL(DFP), PARAMETER :: one = math%one
REAL(DFP) :: rr(4)

nrow = SIZE(x1)
ncol = SIZE(xin, 2)

DO ii = 1, ncol

  rr(1:3) = xin(1:3, ii)
  rr(4) = one - rr(1) - rr(2) - rr(3)

  ans(1:nrow, ii) = rr(4) * x1(1:nrow) &
                    + rr(1) * x2(1:nrow) &
                    + rr(2) * x3(1:nrow) &
                    + rr(3) * x4(1:nrow)
END DO
END PROCEDURE FromUnitTetrahedron2Tetrahedron_

!----------------------------------------------------------------------------
!                                            BarycentricCoordUnitTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordUnitTetrahedron
INTEGER(I4B) :: nrow, ncol
CALL BarycentricCoordUnitTetrahedron_(xin=xin, ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE BarycentricCoordUnitTetrahedron

!----------------------------------------------------------------------------
!                                           BarycentricCoordUnitTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordUnitTetrahedron_
INTEGER(I4B) :: ii

nrow = 4
ncol = SIZE(xin, 2)

DO CONCURRENT(ii=1:ncol)
  ans(1, ii) = math%one - xin(1, ii) - xin(2, ii) - xin(3, ii)
  ans(2, ii) = xin(1, ii)
  ans(3, ii) = xin(2, ii)
  ans(4, ii) = xin(3, ii)
END DO
END PROCEDURE BarycentricCoordUnitTetrahedron_

!----------------------------------------------------------------------------
!                                           BarycentricCoordBiUnitTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordBiUnitTetrahedron
INTEGER(I4B) :: nrow, ncol
CALL BarycentricCoordBiUnitTetrahedron_(xin=xin, ans=ans, nrow=nrow, &
                                        ncol=ncol)
END PROCEDURE BarycentricCoordBiUnitTetrahedron

!----------------------------------------------------------------------------
!                                         BarycentricCoordBiUnitTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordBiUnitTetrahedron_
INTEGER(I4B) :: ii

nrow = 4
ncol = SIZE(xin, 2)

DO CONCURRENT(ii=1:ncol)
  ans(1, ii) = -math%half * (math%one + xin(1, ii) + xin(2, ii) + xin(3, ii))
  ans(2, ii) = math%half * (math%one + xin(1, ii))
  ans(3, ii) = math%half * (math%one + xin(2, ii))
  ans(4, ii) = math%half * (math%one + xin(3, ii))
END DO

END PROCEDURE BarycentricCoordBiUnitTetrahedron_

!----------------------------------------------------------------------------
!                                                BarycentricCoordTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordTetrahedron
INTEGER(I4B) :: nrow, ncol
! the result for unsupported names
ans = math%zero
CALL BarycentricCoordTetrahedron_(xin=xin, refTetrahedron=refTetrahedron, &
                                  ans=ans, nrow=nrow, ncol=ncol)
END PROCEDURE BarycentricCoordTetrahedron

!----------------------------------------------------------------------------
!                                               BarycentricCoordTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE BarycentricCoordTetrahedron_
SELECT CASE (refTetrahedron(1:1))
CASE ("B", "b")
  CALL BarycentricCoordBiUnitTetrahedron_(xin=xin, ans=ans, nrow=nrow, &
                                          ncol=ncol)
CASE ("U", "u")
  CALL BarycentricCoordUnitTetrahedron_(xin=xin, ans=ans, nrow=nrow, &
                                        ncol=ncol)

CASE DEFAULT

  ! unsupported names: nothing is written
  nrow = 0
  ncol = 0

END SELECT
END PROCEDURE BarycentricCoordTetrahedron_

!----------------------------------------------------------------------------
!                                     FromBiUnitTetrahedron2BiUnitHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTetrahedron2BiUnitHexahedron
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitTetrahedron2BiUnitHexahedron_(xin, ans, nrow, ncol)
END PROCEDURE FromBiUnitTetrahedron2BiUnitHexahedron

!----------------------------------------------------------------------------
!                                    FromBiUnitTetrahedron2BiUnitHexahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitTetrahedron2BiUnitHexahedron_
INTEGER(I4B) :: ii
REAL(DFP) :: pt(3)

nrow = 3
ncol = SIZE(xin, 2)

DO ii = 1, ncol
  pt = xin(1:3, ii)
  CALL CollapseTetrahedron(xin=pt, ans=ans(1:3, ii))
END DO
END PROCEDURE FromBiUnitTetrahedron2BiUnitHexahedron_

!----------------------------------------------------------------------------
!                                                        CollapseTetrahedron
!----------------------------------------------------------------------------

! Maps one point of the biunit tetrahedron to the biunit hexahedron
PURE SUBROUTINE CollapseTetrahedron(xin, ans)
  REAL(DFP), INTENT(IN) :: xin(3)
  !! point in the biunit tetrahedron
  REAL(DFP), INTENT(INOUT) :: ans(:)
  !! point in the biunit hexahedron, `SIZE(ans) >= 3`

  REAL(DFP) :: alpha, beta

  alpha = xin(2) + xin(3)
  beta = math%one - xin(3)

  ! at the collapsed points the formulas divide by zero
  IF (ABS(alpha) .LE. collapse_tol) THEN
    ans(1) = -math%one
  ELSE
    ans(1) = -(math%two + math%two * xin(1) + alpha) / alpha
  END IF

  IF (ABS(beta) .LE. collapse_tol) THEN
    ans(2) = -math%one
  ELSE
    ans(2) = (math%one + math%two * xin(2) + xin(3)) / beta
  END IF

  ans(3) = xin(3)
END SUBROUTINE CollapseTetrahedron

!----------------------------------------------------------------------------
!                                     FromBiUnitHexahedron2BiUnitTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2BiUnitTetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitHexahedron2BiUnitTetrahedron_(xin, ans, nrow, ncol)
END PROCEDURE FromBiUnitHexahedron2BiUnitTetrahedron

!----------------------------------------------------------------------------
!                                    FromBiUnitHexahedron2BiUnitTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2BiUnitTetrahedron_
INTEGER(I4B), PARAMETER :: ten = 10
INTEGER(I4B) :: ii
REAL(DFP) :: rr(ten)
REAL(DFP), PARAMETER :: one = math%one

nrow = 3
ncol = SIZE(xin, 2)

DO ii = 1, ncol

  rr(1:3) = xin(1:3, ii)

  rr(4) = one + rr(1)
  rr(5) = one - rr(2)
  rr(6) = one - rr(3)
  rr(7) = 0.25_DFP * rr(4) * rr(5) * rr(6)
  rr(8) = one + rr(2)
  rr(9) = math%half * rr(8) * rr(6)

  ans(1, ii) = rr(7) - one
  ans(2, ii) = rr(9) - one
  ans(3, ii) = rr(3)

END DO

END PROCEDURE FromBiUnitHexahedron2BiUnitTetrahedron_

!----------------------------------------------------------------------------
!                                       FromUnitTetrahedron2BiUnitHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTetrahedron2BiUnitHexahedron
INTEGER(I4B) :: nrow, ncol
CALL FromUnitTetrahedron2BiUnitHexahedron_(xin, ans, nrow, ncol)
END PROCEDURE FromUnitTetrahedron2BiUnitHexahedron

!----------------------------------------------------------------------------
!                                      FromUnitTetrahedron2BiUnitHexahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromUnitTetrahedron2BiUnitHexahedron_
INTEGER(I4B) :: ii
REAL(DFP) :: pt(3)

nrow = 3
ncol = SIZE(xin, 2)

DO ii = 1, ncol
  ! unit to biunit tetrahedron
  pt = math%two * xin(1:3, ii) - math%one
  CALL CollapseTetrahedron(xin=pt, ans=ans(1:3, ii))
END DO
END PROCEDURE FromUnitTetrahedron2BiUnitHexahedron_

!----------------------------------------------------------------------------
!                                       FromBiUnitHexahedron2UnitTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2UnitTetrahedron
INTEGER(I4B) :: nrow, ncol
CALL FromBiUnitHexahedron2UnitTetrahedron_(xin, ans, nrow, ncol)
END PROCEDURE FromBiUnitHexahedron2UnitTetrahedron

!----------------------------------------------------------------------------
!                                      FromBiUnitHexahedron2UnitTetrahedron_
!----------------------------------------------------------------------------

MODULE PROCEDURE FromBiUnitHexahedron2UnitTetrahedron_
INTEGER(I4B) :: ii, jj
REAL(DFP), PARAMETER :: half = math%half, one = math%one

CALL FromBiUnitHexahedron2BiUnitTetrahedron_(xin=xin, ans=ans, &
                                             nrow=nrow, ncol=ncol)

! biunit to unit tetrahedron, in place and only in the block written
! above; passing ans as both xin and ans of
! FromBiUnitTetrahedron2UnitTetrahedron_ would alias the arguments
! and reset nrow, ncol to the size of ans
DO CONCURRENT(ii=1:nrow, jj=1:ncol)
  ans(ii, jj) = half * (one + ans(ii, jj))
END DO

END PROCEDURE FromBiUnitHexahedron2UnitTetrahedron_

!----------------------------------------------------------------------------
!                                                             JacobianLine
!----------------------------------------------------------------------------

MODULE PROCEDURE JacobianLine
CHARACTER(2) :: acase
REAL(DFP) :: length

acase(1:1) = UpperCase(from(1:1))
acase(2:2) = UpperCase(to(1:1))

! the result for unknown names, and when xij is needed but absent
ans = math%zero

SELECT CASE (acase)
CASE ("BB", "UU", "LL")
  ans = math%one

CASE ("BU")
  ans = math%half

CASE ("UB")
  ans = math%two

CASE ("BL", "UL", "LB", "LU")
  IF (.NOT. PRESENT(xij)) RETURN

  length = NORM2(xij(:, 2) - xij(:, 1))

  SELECT CASE (acase)
  CASE ("BL")
    ans = length / math%two
  CASE ("UL")
    ans = length
  CASE ("LB")
    ans = math%two / length
  CASE ("LU")
    ans = math%one / length
  CASE DEFAULT
  END SELECT

CASE DEFAULT
END SELECT
END PROCEDURE JacobianLine

!----------------------------------------------------------------------------
!                                                         JacobianTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE JacobianTriangle
REAL(DFP) :: area0

! the result for unknown names, and when xij is needed but absent
ans = math%zero

SELECT CASE (UpperCase(from(1:1)))
CASE ("B")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = math%one
  CASE ("U")
    ans = 0.25_DFP
  CASE ("T")
    IF (PRESENT(xij)) THEN

      IF (SIZE(xij, 1) .EQ. 2_I4B) THEN
        CALL TriangleArea2D(xij(1:2, 1:3), ans)
        ans = ABS(ans)
      ELSE
        CALL TriangleArea3D(xij(1:3, 1:3), ans)
      END IF

      ans = ans / math%two

    END IF
  CASE DEFAULT
  END SELECT
CASE ("U")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = 4.0_DFP
  CASE ("U")
    ans = math%one

  CASE ("T")
    IF (PRESENT(xij)) THEN
      IF (SIZE(xij, 1) .EQ. 2_I4B) THEN
        CALL TriangleArea2D(xij(1:2, 1:3), ans)
        ans = ABS(ans)
      ELSE
        CALL TriangleArea3D(xij(1:3, 1:3), ans)
      END IF
      ans = ans / math%half
    END IF
  CASE DEFAULT
  END SELECT

CASE ("T")

  IF (UpperCase(to(1:1)) .EQ. "T") THEN
    ans = math%one
    RETURN
  END IF

  area0 = math%one
  IF (PRESENT(xij)) THEN
    IF (SIZE(xij, 1) .EQ. 2_I4B) THEN
      CALL TriangleArea2D(xij(1:2, 1:3), area0)
      area0 = ABS(area0)
    ELSE IF (SIZE(xij, 1) .EQ. 3_I4B) THEN
      CALL TriangleArea3D(xij(1:3, 1:3), area0)
    END IF
  ELSE
    RETURN
  END IF

  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = math%two / area0
  CASE ("U")
    ans = math%half / area0
  CASE DEFAULT
  END SELECT

CASE DEFAULT
END SELECT
END PROCEDURE JacobianTriangle

!----------------------------------------------------------------------------
!                                                         JacobianQuadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE JacobianQuadrangle
REAL(DFP) :: area0

! the result for unknown names, and when xij is needed but absent
ans = math%zero

SELECT CASE (UpperCase(from(1:1)))
CASE ("B")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = math%one
  CASE ("U")
    ans = 0.25_DFP

  CASE ("Q")
    IF (PRESENT(xij)) THEN
      IF (SIZE(xij, 1) .EQ. 2_I4B) THEN
        CALL Area2D_Quadrangle(xij(1:2, 1:4), ans)
        ans = ABS(ans)
      ELSE
        CALL Area3D_Quadrangle(xij(1:3, 1:4), ans)
      END IF
      ans = ans / 4.0_DFP
    END IF
  CASE DEFAULT
  END SELECT

CASE ("U")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = 4.0_DFP
  CASE ("U")
    ans = math%one

  CASE ("Q")
    IF (PRESENT(xij)) THEN
      IF (SIZE(xij, 1) .EQ. 2_I4B) THEN
        CALL Area2D_Quadrangle(xij(1:2, 1:4), ans)
        ans = ABS(ans)
      ELSE
        CALL Area3D_Quadrangle(xij(1:3, 1:4), ans)
      END IF
    END IF
  CASE DEFAULT
  END SELECT

CASE ("Q")

  IF (UpperCase(to(1:1)) .EQ. "Q") THEN
    ans = math%one
    RETURN
  END IF

  IF (PRESENT(xij)) THEN
    IF (SIZE(xij, 1) .EQ. 2_I4B) THEN
      CALL Area2D_Quadrangle(xij(1:2, 1:4), area0)
      area0 = ABS(area0)
    ELSE
      CALL Area3D_Quadrangle(xij(1:3, 1:4), area0)
    END IF
  ELSE
    RETURN
  END IF

  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = 4.0_DFP / area0
  CASE ("U")
    ans = math%one / area0
  CASE DEFAULT
  END SELECT

CASE DEFAULT
END SELECT
END PROCEDURE JacobianQuadrangle

!----------------------------------------------------------------------------
!                                                         JacobianHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE JacobianHexahedron
REAL(DFP) :: ans0

! the result for unknown names, and when xij is needed but absent
ans = math%zero

SELECT CASE (UpperCase(from(1:1)))
CASE ("B")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = math%one
  CASE ("U")
    ans = 0.125_DFP
  CASE ("H")
    IF (PRESENT(xij)) THEN
      CALL Volume3D_Hexahedron(xij(1:3, 1:8), ans)
      ans = ABS(ans)
      CALL Volume3D_Hexahedron(RefCoord_Hexahedron(from), ans0)
      ans = ans / ans0
    END IF
  CASE DEFAULT
  END SELECT

CASE ("U")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = 8.0_DFP
  CASE ("U")
    ans = math%one
  CASE ("H")
    IF (PRESENT(xij)) THEN
      CALL Volume3D_Hexahedron(xij(1:3, 1:8), ans)
      ans = ABS(ans)
      CALL Volume3D_Hexahedron(RefCoord_Hexahedron(from), ans0)
      ans = ans / ans0
    END IF
  CASE DEFAULT
  END SELECT

CASE ("H")

  IF (UpperCase(to(1:1)) .EQ. "H") THEN
    ans = math%one
    RETURN
  END IF

  IF (PRESENT(xij)) THEN
    CALL Volume3D_Hexahedron(xij(1:3, 1:8), ans0)
    ans0 = ABS(ans0)
  ELSE
    RETURN
  END IF

  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B", "U")
    CALL Volume3D_Hexahedron(RefCoord_Hexahedron(to), ans)
    ans = ans / ans0
  CASE DEFAULT
  END SELECT

CASE DEFAULT
END SELECT
END PROCEDURE JacobianHexahedron

!----------------------------------------------------------------------------
!                                                        JacobianTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE JacobianTetrahedron
REAL(DFP) :: ans0

! the result for unknown names, and when xij is needed but absent
ans = math%zero

SELECT CASE (UpperCase(from(1:1)))
CASE ("B")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = math%one
  CASE ("U")
    ans = 0.125_DFP
  CASE ("T")
    IF (PRESENT(xij)) THEN
      CALL Volume3D_Tetrahedron(xij(1:3, 1:4), ans)
      CALL Volume3D_Tetrahedron(RefCoord_Tetrahedron(from), ans0)
      ans = ans / ans0
    END IF
  CASE DEFAULT
  END SELECT

CASE ("U")
  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B")
    ans = 8.0_DFP
  CASE ("U")
    ans = math%one
  CASE ("T")
    IF (PRESENT(xij)) THEN
      CALL Volume3D_Tetrahedron(xij(1:3, 1:4), ans)
      CALL Volume3D_Tetrahedron(RefCoord_Tetrahedron(from), ans0)
      ans = ans / ans0
    END IF
  CASE DEFAULT
  END SELECT

CASE ("T")

  IF (UpperCase(to(1:1)) .EQ. "T") THEN
    ans = math%one
    RETURN
  END IF

  IF (PRESENT(xij)) THEN
    CALL Volume3D_Tetrahedron(xij(1:3, 1:4), ans0)
  ELSE
    RETURN
  END IF

  SELECT CASE (UpperCase(to(1:1)))
  CASE ("B", "U")
    CALL Volume3D_Tetrahedron(RefCoord_Tetrahedron(to), ans)
    ans = ans / ans0
  CASE DEFAULT
  END SELECT

CASE DEFAULT
END SELECT
END PROCEDURE JacobianTetrahedron

END SUBMODULE Methods

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing QuadraturePoint_Hexahedron and
! QuadraturePoint_Hexahedron_, tensor product quadrature on a hexahedron

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: QuadraturePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: QuadraturePoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Rows 1 to 3 of the result are x, y, z; row 4 is the weight

! Test 1: order 3 Gauss-Legendre on [-1, 1]^3: 2 x 2 x 2 points
! The weights sum to the volume 8
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)

  q = QuadraturePoint_Hexahedron(order=3_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [4, 8]), "order 3: shape is (4, 8)")
  CALL OK(ABS(SUM(q(4, :)) - 8.0_DFP) .LT. tol, "order 3: weights sum to 8")
  CALL OK(MAXVAL(ABS(ABS(q(1:3, :)) - 1.0_DFP / SQRT(3.0_DFP))) .LT. tol, &
          "order 3: points are +-1/sqrt(3)")
END BLOCK

! Test 2: order 6 integrates x^2 y^2 z^2 exactly, the integral is 8/27
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: s

  q = QuadraturePoint_Hexahedron(order=6_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT")
  s = SUM(q(4, :) * q(1, :)**2 * q(2, :)**2 * q(3, :)**2)
  CALL OK(ABS(s - 8.0_DFP / 27.0_DFP) .LT. tol, &
          "order 6: integral of x^2 y^2 z^2 is 8/27")
END BLOCK

! Test 3: the unit cube [0, 1]^3, integral of x y z is 1/8
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: s

  q = QuadraturePoint_Hexahedron(order=3_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="UNIT")
  s = SUM(q(4, :) * q(1, :) * q(2, :) * q(3, :))
  CALL OK(ABS(SUM(q(4, :)) - 1.0_DFP) .LT. tol, "UNIT: weights sum to 1")
  CALL OK(MINVAL(q(1:3, :)) .GT. 0.0_DFP .AND. &
          MAXVAL(q(1:3, :)) .LT. 1.0_DFP, "UNIT: points inside [0, 1]")
  CALL OK(ABS(s - 0.125_DFP) .LT. tol, "UNIT: integral of xyz is 1/8")
END BLOCK

! Test 4: xij maps to the box [0,2] x [0,1] x [0,3], volume 6
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: xij(3, 8)

  xij = RESHAPE([0, 0, 0, 2, 0, 0, 2, 1, 0, 0, 1, 0, &
                 0, 0, 3, 2, 0, 3, 2, 1, 3, 0, 1, 3], [3, 8])
  q = QuadraturePoint_Hexahedron(order=3_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT", xij=xij)
  CALL OK(ABS(SUM(q(4, :)) - 6.0_DFP) .LT. tol, "box: weights sum to 6")
  CALL OK(ABS(SUM(q(4, :) * q(1, :)) - 6.0_DFP) .LT. tol, &
          "box: integral of x is 6")
END BLOCK

! Test 5: a different order and point type in each direction
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)

  q = QuadraturePoint_Hexahedron(p=1_I4B, q=3_I4B, r=3_I4B, &
                                 quadType1=qpopt%GaussLegendre, &
                                 quadType2=qpopt%GaussLegendre, &
                                 quadType3=qpopt%GaussLegendreLobatto, &
                                 refHexahedron="BIUNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [4, 6]), "p=1, q=3, r=3 (GLL): 1*2*3 points")
  CALL OK(ABS(SUM(q(4, :)) - 8.0_DFP) .LT. tol, "p,q,r: weights sum to 8")
END BLOCK

! Test 6: number of points given directly
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :), q2(:, :)

  q = QuadraturePoint_Hexahedron(nips=[2_I4B], &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT")
  q2 = QuadraturePoint_Hexahedron(order=3_I4B, &
                                  quadType=qpopt%GaussLegendre, &
                                  refHexahedron="BIUNIT")
  CALL OK(MAXVAL(ABS(q - q2)) .LT. tol, "nips=2 equals order 3")

  q = QuadraturePoint_Hexahedron(nipsx=[1_I4B], nipsy=[2_I4B], &
                                 nipsz=[3_I4B], &
                                 quadType1=qpopt%GaussLegendre, &
                                 quadType2=qpopt%GaussLegendre, &
                                 quadType3=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT")
  CALL OK(ALL(SHAPE(q) .EQ. [4, 6]), "nipsx=1, nipsy=2, nipsz=3: 6 points")
  CALL OK(ABS(SUM(q(4, :)) - 8.0_DFP) .LT. tol, "nips x,y,z: weights sum")
END BLOCK

! Test 7: the subroutines write into a larger array
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: ans(5, 20)
  INTEGER(I4B) :: nrow, ncol

  q = QuadraturePoint_Hexahedron(order=3_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT")

  CALL QuadraturePoint_Hexahedron_(order=3_I4B, &
                                   quadType=qpopt%GaussLegendre, &
                                   refHexahedron="BIUNIT", ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8, "order: nrow=4, ncol=8")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:8) - q)) .LT. tol, "order: same points")

  CALL QuadraturePoint_Hexahedron_(p=3_I4B, q=3_I4B, r=3_I4B, &
                                   quadType1=qpopt%GaussLegendre, &
                                   quadType2=qpopt%GaussLegendre, &
                                   quadType3=qpopt%GaussLegendre, &
                                   refHexahedron="BIUNIT", ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8, "p,q,r: nrow=4, ncol=8")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:8) - q)) .LT. tol, "p,q,r: same points")

  CALL QuadraturePoint_Hexahedron_(nips=[2_I4B], &
                                   quadType=qpopt%GaussLegendre, &
                                   refHexahedron="BIUNIT", ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8, "nips: nrow=4, ncol=8")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:8) - q)) .LT. tol, "nips: same points")

  CALL QuadraturePoint_Hexahedron_(nipsx=[2_I4B], nipsy=[2_I4B], &
                                   nipsz=[2_I4B], &
                                   quadType1=qpopt%GaussLegendre, &
                                   quadType2=qpopt%GaussLegendre, &
                                   quadType3=qpopt%GaussLegendre, &
                                   refHexahedron="BIUNIT", ans=ans, &
                                   nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8, "nips x,y,z: nrow=4, ncol=8")
  CALL OK(MAXVAL(ABS(ans(1:4, 1:8) - q)) .LT. tol, &
          "nips x,y,z: same points")
END BLOCK

END PROGRAM main

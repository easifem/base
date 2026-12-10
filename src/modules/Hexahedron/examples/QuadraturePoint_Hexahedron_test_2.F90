!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing QuadraturePoint_Hexahedron and
! QuadraturePoint_Hexahedron_ on hexahedra that are not parallelepipeds

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: QuadraturePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: QuadraturePoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the unit cube with vertex 7 moved to (2, 2, 2)
! The map from (a, b, c) in the unit cube is x = a + abc, and the same for
! y and z. Its Jacobian is 1 + ab + bc + ca, so the volume is 7/4 and the
! integral of x is 5/4
BLOCK
  REAL(DFP), ALLOCATABLE :: q(:, :)
  REAL(DFP) :: xij(3, 8)
  INTEGER(I4B) :: ii

  xij = RESHAPE([0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, &
                 0, 0, 1, 1, 0, 1, 2, 2, 2, 0, 1, 1], [3, 8])
  q = QuadraturePoint_Hexahedron(order=3_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refHexahedron="BIUNIT", xij=xij)
  CALL OK(ABS(SUM(q(4, :)) - 1.75_DFP) .LT. tol, &
          "moved vertex: weights sum to 7/4")
  DO ii = 1, 3
    CALL OK(ABS(SUM(q(4, :) * q(ii, :)) - 1.25_DFP) .LT. tol, &
            "moved vertex: integral of a coordinate is 5/4")
  END DO
END BLOCK

! Test 2: a frustum, with the bottom [-1, 1]^2 at z = 0 and the top
! [-1/2, 1/2]^2 at z = 1. The area at z is (2 - z)^2, so the volume is 7/3
! and the integral of z is 11/12
BLOCK
  REAL(DFP), PARAMETER :: o = 1.0_DFP, h = 0.5_DFP, n = 0.0_DFP
  REAL(DFP) :: xij(3, 8), ans(5, 20)
  INTEGER(I4B) :: nrow, ncol

  xij = RESHAPE([-o, -o, n, o, -o, n, o, o, n, -o, o, n, &
                 -h, -h, o, h, -h, o, h, h, o, -h, h, o], [3, 8])
  CALL QuadraturePoint_Hexahedron_(nipsx=[2_I4B], nipsy=[2_I4B], &
                                   nipsz=[2_I4B], &
                                   quadType1=qpopt%GaussLegendre, &
                                   quadType2=qpopt%GaussLegendre, &
                                   quadType3=qpopt%GaussLegendre, &
                                   refHexahedron="BIUNIT", xij=xij, &
                                   ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 8, "frustum: nrow=4, ncol=8")
  CALL OK(ABS(SUM(ans(4, 1:ncol)) - 7.0_DFP / 3.0_DFP) .LT. tol, &
          "frustum: weights sum to 7/3")
  CALL OK(ABS(SUM(ans(4, 1:ncol) * ans(3, 1:ncol)) &
              - 11.0_DFP / 12.0_DFP) .LT. tol, &
          "frustum: integral of z is 11/12")
END BLOCK

END PROGRAM main

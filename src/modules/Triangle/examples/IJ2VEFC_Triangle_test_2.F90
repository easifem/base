!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing IJ2VEFC_Triangle for order 0

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: BlythPozrikidis_Triangle
USE TriangleInterpolationUtility, ONLY: IJ2VEFC_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: order 0 writes one point and leaves the other columns alone
BLOCK
  REAL(DFP) :: xi(1, 1), eta(1, 1), nodes(2, 3)

  xi = 0.25_DFP
  eta = 0.5_DFP
  nodes = -1.0_DFP
  CALL IJ2VEFC_Triangle(xi=xi, eta=eta, temp=nodes, order=0_I4B, N=1_I4B)
  CALL OK(ALL(ABS(nodes(:, 1) - [0.25_DFP, 0.5_DFP]) .LT. tol), &
          "order 0: one point")
  CALL OK(ALL(nodes(:, 2:3) .EQ. -1.0_DFP), &
          "order 0: other columns do not change")
END BLOCK

! Test 2: the Blyth-Pozrikidis node of order 0 is the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: nodes(:, :)
  LOGICAL :: isok

  nodes = BlythPozrikidis_Triangle(order=0_I4B, &
                                   ipType=ipopt%GaussLegendreLobatto, &
                                   layout="VEFC")
  isok = SIZE(nodes, 1) .EQ. 2 .AND. SIZE(nodes, 2) .EQ. 1
  CALL OK(isok, "order 0: Blyth-Pozrikidis has one node")
  IF (isok) THEN
    CALL OK(ALL(ABS(nodes - 1.0_DFP / 3.0_DFP) .LT. tol), &
            "order 0: Blyth-Pozrikidis node is the centroid")
  END IF
END BLOCK

END PROGRAM main

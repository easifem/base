!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Output domains, order zero and Lobatto nodes of RecursiveNode2D

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode2D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: equidistant nodes of the unit triangle, the last index runs first
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 6)

  expected(1, :) = [0.0_DFP, 0.0_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP, 1.0_DFP]
  expected(2, :) = [0.0_DFP, 0.5_DFP, 1.0_DFP, 0.0_DFP, 0.5_DFP, 0.0_DFP]

  ans = RecursiveNode2D(order=2_I4B, ipType=Equidistance, domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 6]), "UNIT: shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "UNIT: values")
END BLOCK

! Test 2: the default domain is barycentric
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), unitNodes(:, :)

  ans = RecursiveNode2D(order=4_I4B, ipType=Equidistance)
  unitNodes = RecursiveNode2D(order=4_I4B, ipType=Equidistance, &
                              domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 15]), "default domain: shape")
  CALL OK(ALL(ABS(ans(1:2, :) - unitNodes) .LT. tol), &
          "default domain: rows 1 and 2 are the unit coordinates")
END BLOCK

! Test 3: BIUNIT is 2 * UNIT - 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), unitNodes(:, :)

  ans = RecursiveNode2D(order=3_I4B, ipType=Equidistance, domain="BIUNIT")
  unitNodes = RecursiveNode2D(order=3_I4B, ipType=Equidistance, &
                              domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 10]), "BIUNIT: shape")
  CALL OK(ALL(ABS(ans - 2.0_DFP * unitNodes + 1.0_DFP) .LT. tol), &
          "BIUNIT: values")
END BLOCK

! Test 4: equilateral triangle of side 2 with the centroid at the origin
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 3), avar

  avar = 1.0_DFP / SQRT(3.0_DFP)
  expected(1, :) = [-1.0_DFP, 0.0_DFP, 1.0_DFP]
  expected(2, :) = [-avar, 2.0_DFP * avar, -avar]

  ans = RecursiveNode2D(order=1_I4B, ipType=Equidistance, &
                        domain="EQUILATERAL")
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "EQUILATERAL: shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "EQUILATERAL: vertices")

  ans = RecursiveNode2D(order=4_I4B, ipType=Equidistance, &
                        domain="equilateral")
  CALL OK(ALL(ABS(SUM(ans, DIM=2)) .LT. tol), &
          "EQUILATERAL: nodes are centred at the origin")
END BLOCK

! Test 5: order zero gives the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode2D(order=0_I4B, ipType=Equidistance)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 1]), "order 0: shape")
  CALL OK(ALL(ABS(ans - 1.0_DFP / 3.0_DFP) .LT. tol), "order 0: centroid")
END BLOCK

! Test 6: cubic Lobatto nodes, multi-index (0,1,2) is on an edge and
! multi-index (1,1,1) is the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: avar

  avar = 0.5_DFP * (1.0_DFP - 1.0_DFP / SQRT(5.0_DFP))

  ans = RecursiveNode2D(order=3_I4B, ipType=GaussLegendreLobatto, &
                        domain="UNIT")
  CALL OK(ALL(ABS(ans(:, 2) - [0.0_DFP, avar]) .LT. tol), &
          "Lobatto: edge node is the 1D Lobatto node")
  CALL OK(ALL(ABS(ans(:, 6) - 1.0_DFP / 3.0_DFP) .LT. tol), &
          "Lobatto: inner node is the centroid")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Output domains, order zero and Lobatto nodes of RecursiveNode1D

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode1D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: the default domain is barycentric, row 1 increases
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(2, 3)

  expected(1, :) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
  expected(2, :) = [1.0_DFP, 0.5_DFP, 0.0_DFP]

  ans = RecursiveNode1D(order=2_I4B, ipType=Equidistance)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "default domain: shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "default domain: values")
END BLOCK

! Test 2: Cartesian domains return one row
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: unitNodes(3), biunitNodes(3)

  unitNodes = [0.0_DFP, 0.5_DFP, 1.0_DFP]
  biunitNodes = [-1.0_DFP, 0.0_DFP, 1.0_DFP]

  ans = RecursiveNode1D(order=2_I4B, ipType=Equidistance, domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 3]), "UNIT: shape")
  CALL OK(ALL(ABS(ans(1, :) - unitNodes) .LT. tol), "UNIT: values")

  ans = RecursiveNode1D(order=2_I4B, ipType=Equidistance, domain="BIUNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 3]), "BIUNIT: shape")
  CALL OK(ALL(ABS(ans(1, :) - biunitNodes) .LT. tol), "BIUNIT: values")

  ans = RecursiveNode1D(order=2_I4B, ipType=Equidistance, &
                        domain="EQUILATERAL")
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 3]), "EQUILATERAL: shape")
  CALL OK(ALL(ABS(ans(1, :) - biunitNodes) .LT. tol), &
          "EQUILATERAL: values")
END BLOCK

! Test 3: lower case domain names are accepted
BLOCK
  REAL(DFP), ALLOCATABLE :: ans1(:, :), ans2(:, :)

  ans1 = RecursiveNode1D(order=3_I4B, ipType=Equidistance, domain="biunit")
  ans2 = RecursiveNode1D(order=3_I4B, ipType=Equidistance, domain="BIUNIT")
  CALL OK(ALL(ABS(ans1 - ans2) .LT. tol), "lower case domain")
END BLOCK

! Test 4: order zero gives the midpoint
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=0_I4B, ipType=Equidistance)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 1]), "order 0: shape")
  CALL OK(ALL(ABS(ans - 0.5_DFP) .LT. tol), "order 0: midpoint")
END BLOCK

! Test 5: cubic Lobatto nodes are -1, -1/sqrt(5), 1/sqrt(5), 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(4), avar

  avar = 1.0_DFP / SQRT(5.0_DFP)
  expected = [-1.0_DFP, -avar, avar, 1.0_DFP]

  ans = RecursiveNode1D(order=3_I4B, ipType=GaussLegendreLobatto, &
                        domain="BIUNIT")
  CALL OK(ALL(ABS(ans(1, :) - expected) .LT. tol), "Lobatto nodes")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Output domains, order zero and Lobatto nodes of RecursiveNode3D

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode2D
USE RecursiveNodesUtility, ONLY: RecursiveNode3D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: equidistant nodes of the unit tetrahedron
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: expected(3, 10)

  expected(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  expected(:, 2) = [0.0_DFP, 0.0_DFP, 0.5_DFP]
  expected(:, 3) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  expected(:, 4) = [0.0_DFP, 0.5_DFP, 0.0_DFP]
  expected(:, 5) = [0.0_DFP, 0.5_DFP, 0.5_DFP]
  expected(:, 6) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  expected(:, 7) = [0.5_DFP, 0.0_DFP, 0.0_DFP]
  expected(:, 8) = [0.5_DFP, 0.0_DFP, 0.5_DFP]
  expected(:, 9) = [0.5_DFP, 0.5_DFP, 0.0_DFP]
  expected(:, 10) = [1.0_DFP, 0.0_DFP, 0.0_DFP]

  ans = RecursiveNode3D(order=2_I4B, ipType=Equidistance, domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 10]), "UNIT: shape")
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "UNIT: values")
END BLOCK

! Test 2: the default domain is barycentric
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), unitNodes(:, :)

  ans = RecursiveNode3D(order=3_I4B, ipType=Equidistance)
  unitNodes = RecursiveNode3D(order=3_I4B, ipType=Equidistance, &
                              domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 20]), "default domain: shape")
  CALL OK(ALL(ABS(ans(1:3, :) - unitNodes) .LT. tol), &
          "default domain: rows 1 to 3 are the unit coordinates")
END BLOCK

! Test 3: BIUNIT is 2 * UNIT - 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), unitNodes(:, :)

  ans = RecursiveNode3D(order=3_I4B, ipType=Equidistance, domain="BIUNIT")
  unitNodes = RecursiveNode3D(order=3_I4B, ipType=Equidistance, &
                              domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 20]), "BIUNIT: shape")
  CALL OK(ALL(ABS(ans - 2.0_DFP * unitNodes + 1.0_DFP) .LT. tol), &
          "BIUNIT: values")
END BLOCK

! Test 4: regular tetrahedron of side 2 with the centroid at the origin
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: maxError
  INTEGER(I4B) :: ii, jj

  ans = RecursiveNode3D(order=1_I4B, ipType=Equidistance, &
                        domain="EQUILATERAL")

  maxError = 0.0_DFP
  DO ii = 1, 4
    DO jj = ii + 1, 4
      maxError = MAX(maxError, &
                     ABS(NORM2(ans(:, ii) - ans(:, jj)) - 2.0_DFP))
    END DO
  END DO

  CALL OK(ALL(SHAPE(ans) .EQ. [3, 4]), "EQUILATERAL: shape")
  CALL OK(maxError .LT. tol, "EQUILATERAL: all edges have length 2")
  CALL OK(ALL(ABS(SUM(ans, DIM=2)) .LT. tol), &
          "EQUILATERAL: centroid at the origin")
END BLOCK

! Test 5: order zero gives the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode3D(order=0_I4B, ipType=Equidistance)
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 1]), "order 0: shape")
  CALL OK(ALL(ABS(ans - 0.25_DFP) .LT. tol), "order 0: centroid")
END BLOCK

! Test 6: the first 15 nodes of order 4 are on the face where the first
! barycentric coordinate is zero, they are the triangle nodes
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), face(:, :)

  ans = RecursiveNode3D(order=4_I4B, ipType=GaussLegendreLobatto)
  face = RecursiveNode2D(order=4_I4B, ipType=GaussLegendreLobatto)

  CALL OK(ALL(ABS(ans(1, 1:15)) .LT. tol), "Lobatto: nodes on the face")
  CALL OK(ALL(ABS(ans(2:4, 1:15) - face) .LT. tol), &
          "Lobatto: face nodes are the triangle nodes")
END BLOCK

END PROGRAM main

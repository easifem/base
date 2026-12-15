!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: RecursiveNode1D reads domain names without regard to case.
!
! An unknown or too short domain name gives a 0 by 0 array and prints an
! error message.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE RecursiveNodesUtility, ONLY: RecursiveNode1D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: mixed case "bI" gives biunit nodes
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=1_I4B, ipType=Equidistance, domain="bI")
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 2]), "bI: shape")
  CALL OK(ALL(ABS(ans(1, :) - [-1.0_DFP, 1.0_DFP]) .LT. tol), &
          "bI: values")
END BLOCK

! Test 2: mixed case "bA" gives two filled barycentric rows
BLOCK
  REAL(DFP), ALLOCATABLE :: ans1(:, :), ans2(:, :)

  ans1 = RecursiveNode1D(order=2_I4B, ipType=Equidistance, domain="bA")
  ans2 = RecursiveNode1D(order=2_I4B, ipType=Equidistance)
  CALL OK(ALL(SHAPE(ans1) .EQ. [2, 3]), "bA: shape")
  CALL OK(ALL(ABS(ans1 - ans2) .LT. tol), "bA: same as default")
END BLOCK

! Test 3: mixed case "eQ" gives the same nodes as "EQUILATERAL"
BLOCK
  REAL(DFP), ALLOCATABLE :: ans1(:, :), ans2(:, :)

  ans1 = RecursiveNode1D(order=3_I4B, ipType=Equidistance, domain="eQ")
  ans2 = RecursiveNode1D(order=3_I4B, ipType=Equidistance, &
                         domain="EQUILATERAL")
  CALL OK(ALL(SHAPE(ans1) .EQ. SHAPE(ans2)), "eQ: shape")
  CALL OK(ALL(ABS(ans1 - ans2) .LT. tol), "eQ: values")
END BLOCK

! Test 4: an unknown name gives a 0 by 0 array
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=2_I4B, ipType=Equidistance, domain="XY")
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), "XY: 0 by 0")
END BLOCK

! Test 5: a one letter name gives a 0 by 0 array
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = RecursiveNode1D(order=2_I4B, ipType=Equidistance, domain="B")
  CALL OK(ALL(SHAPE(ans) .EQ. [0, 0]), "B: 0 by 0")
END BLOCK

END PROGRAM main

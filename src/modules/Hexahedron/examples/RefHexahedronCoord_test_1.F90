!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing RefHexahedronCoord (generic RefCoord_Hexahedron) for
! the unit and biunit hexahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefHexahedronCoord
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: biunit hexahedron, [-1,1]^3
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij = RefHexahedronCoord("BIUNIT")
  CALL OK(ALL(ABS(xij(:, 1) - [-1.0_DFP, -1.0_DFP, -1.0_DFP]) .LT. tol), &
          "biunit: node 1 is (-1,-1,-1)")
  CALL OK(ALL(ABS(xij(:, 3) - [1.0_DFP, 1.0_DFP, -1.0_DFP]) .LT. tol), &
          "biunit: node 3 is (1,1,-1)")
  CALL OK(ALL(ABS(xij(:, 7) - [1.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
          "biunit: node 7 is (1,1,1)")
  CALL OK(ABS(SUM(xij)) .LT. tol, "biunit: centroid is the origin")
END BLOCK

! Test 2: unit hexahedron, [0,1]^3, through the generic name
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij = RefCoord_Hexahedron("UNIT")
  CALL OK(ALL(ABS(xij(:, 1)) .LT. tol), "unit: node 1 is (0,0,0)")
  CALL OK(ALL(ABS(xij(:, 2) - [1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "unit: node 2 is (1,0,0)")
  CALL OK(ALL(ABS(xij(:, 8) - [0.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
          "unit: node 8 is (0,1,1)")
END BLOCK

! Test 3: lower case names are accepted
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij = RefHexahedronCoord("unit")
  CALL OK(ALL(ABS(xij(:, 7) - 1.0_DFP) .LT. tol), &
          "lower case unit: node 7 is (1,1,1)")
END BLOCK

END PROGRAM main

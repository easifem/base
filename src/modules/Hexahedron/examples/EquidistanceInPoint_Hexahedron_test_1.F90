!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing EquidistanceInPoint_Hexahedron, equally spaced nodes
! strictly inside a hexahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistanceInPoint_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: order 2 has one interior node, the centre
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistanceInPoint_Hexahedron(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 1]), "order 2: shape is (3, 1)")
  CALL OK(MAXVAL(ABS(x)) .LT. tol, "order 2: the centre")
END BLOCK

! Test 2: order 3 has 8 interior nodes at (+-1/3, +-1/3, +-1/3)
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistanceInPoint_Hexahedron(order=3_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 8]), "order 3: shape is (3, 8)")
  CALL OK(MAXVAL(ABS(ABS(x) - 1.0_DFP / 3.0_DFP)) .LT. tol, &
          "order 3: all coordinates are +-1/3")
END BLOCK

! Test 3: order 1 has no interior node
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistanceInPoint_Hexahedron(order=1_I4B)
  CALL OK(SIZE(x, 2) .EQ. 0, "order 1: no interior node")
END BLOCK

! Test 4: orders p=2, q=3, r=2 give 2 nodes at (0, +-1/3, 0)
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistanceInPoint_Hexahedron(p=2_I4B, q=3_I4B, r=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 2]), "p=2,q=3,r=2: shape is (3, 2)")
  CALL OK(MAXVAL(ABS(x(1, :))) .LT. tol, "p=2,q=3,r=2: x = 0")
  CALL OK(MAXVAL(ABS(x(3, :))) .LT. tol, "p=2,q=3,r=2: z = 0")
  CALL OK(ABS(SUM(x(2, :))) .LT. tol .AND. &
          MAXVAL(ABS(ABS(x(2, :)) - 1.0_DFP / 3.0_DFP)) .LT. tol, &
          "p=2,q=3,r=2: y = -1/3 and 1/3")
END BLOCK

END PROGRAM main

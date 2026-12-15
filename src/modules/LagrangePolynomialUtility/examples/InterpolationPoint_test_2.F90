!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: InterpolationPoint returns the points of a hexahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE LagrangePolynomialUtility, ONLY: InterpolationPoint
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: verts(3, 8)

verts = RESHAPE([-1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                 -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])

! Test 1: order 1 gives the eight vertices of the biunit hexahedron
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint(order=1_I4B, elemType=Hexahedron, &
                         ipType=Equidistance, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 8]), "order 1: shape is (3, 8)")
  CALL OK(MAXVAL(ABS(x - verts)) .LT. tol, "order 1: the vertices")
END BLOCK

! Test 2: order 2 equidistance points equal EquidistancePoint_Hexahedron
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)
  x = InterpolationPoint(order=2_I4B, elemType=Hexahedron, &
                         ipType=Equidistance, layout="VEFC")
  y = EquidistancePoint_Hexahedron(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 27]), "order 2: shape is (3, 27)")
  CALL OK(MAXVAL(ABS(x - y)) .LT. tol, &
          "order 2: same as EquidistancePoint_Hexahedron")
END BLOCK

! Test 3: xij maps the points to the box [0,2] x [0,1] x [0,3]
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: xij(3, 8)
  xij(1, :) = verts(1, :) + 1.0_DFP
  xij(2, :) = (verts(2, :) + 1.0_DFP) * 0.5_DFP
  xij(3, :) = (verts(3, :) + 1.0_DFP) * 1.5_DFP
  x = InterpolationPoint(order=2_I4B, elemType=Hexahedron, &
                         ipType=Equidistance, layout="VEFC", xij=xij)
  CALL OK(MAXVAL(ABS(x(:, 1:8) - xij)) .LT. tol, "box: vertices are xij")
  CALL OK(MAXVAL(ABS(x(:, 27) - [1.0_DFP, 0.5_DFP, 1.5_DFP])) .LT. tol, &
          "box: node 27 is the box centre")
END BLOCK

END PROGRAM main

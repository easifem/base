!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing InterpolationPoint_Hexahedron, interpolation points in
! VEFC or INCREASING order

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: verts(3, 8)

verts = RESHAPE([-1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                 -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])

! Test 1: equidistance points in VEFC order equal
! EquidistancePoint_Hexahedron
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)

  x = InterpolationPoint_Hexahedron(order=2_I4B, &
                                    ipType=ipopt%Equidistance, &
                                    layout="VEFC")
  y = EquidistancePoint_Hexahedron(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 27]), "order 2: shape is (3, 27)")
  CALL OK(MAXVAL(ABS(x - y)) .LT. tol, &
          "order 2 equidistance VEFC: same as EquidistancePoint")
END BLOCK

! Test 2: order 1 Gauss-Legendre-Lobatto points are the vertices
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = InterpolationPoint_Hexahedron(order=1_I4B, &
                                    ipType=ipopt%GaussLegendreLobatto, &
                                    layout="VEFC")
  CALL OK(MAXVAL(ABS(x - verts)) .LT. tol, "order 1 GLL: the vertices")
END BLOCK

! Test 3: a different order and point type in each direction
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), y(:, :)

  x = InterpolationPoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, &
                                    ipType1=ipopt%Equidistance, &
                                    ipType2=ipopt%GaussLegendreLobatto, &
                                    ipType3=ipopt%Equidistance, &
                                    layout="VEFC")
  y = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 12]), "p=2,q=1,r=1: shape is (3, 12)")
  CALL OK(MAXVAL(ABS(x - y)) .LT. tol, &
          "p=2,q=1,r=1 VEFC: same as EquidistancePoint")
END BLOCK

! Test 4: xij maps the points to the box [0,2] x [0,1] x [0,3]
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: xij(3, 8)

  xij(1, :) = (verts(1, :) + 1.0_DFP)
  xij(2, :) = (verts(2, :) + 1.0_DFP) * 0.5_DFP
  xij(3, :) = (verts(3, :) + 1.0_DFP) * 1.5_DFP
  x = InterpolationPoint_Hexahedron(order=2_I4B, &
                                    ipType=ipopt%Equidistance, &
                                    layout="VEFC", xij=xij)
  CALL OK(MAXVAL(ABS(x(:, 1:8) - xij)) .LT. tol, "box: vertices are xij")
  CALL OK(MAXVAL(ABS(x(:, 27) - [1.0_DFP, 0.5_DFP, 1.5_DFP])) .LT. tol, &
          "box: node 27 is the box centre")
END BLOCK

! Test 5: INCREASING layout, x is the slowest and z the fastest index
! Point (i, j, k) is column (i - 1) * 4 + (j - 1) * 2 + k
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = InterpolationPoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B, &
                                    ipType1=ipopt%Equidistance, &
                                    ipType2=ipopt%Equidistance, &
                                    ipType3=ipopt%Equidistance, &
                                    layout="INCREASING")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 12]), "INCREASING: shape is (3, 12)")
  CALL OK(MAXVAL(ABS(x(:, 1) + 1.0_DFP)) .LT. tol, &
          "INCREASING: point 1 is (-1, -1, -1)")
  CALL OK(MAXVAL(ABS(x(:, 2) - [-1.0_DFP, -1.0_DFP, 1.0_DFP])) .LT. tol, &
          "INCREASING: point 2 is (-1, -1, 1)")
  CALL OK(MAXVAL(ABS(x(:, 3) - [-1.0_DFP, 1.0_DFP, -1.0_DFP])) .LT. tol, &
          "INCREASING: point 3 is (-1, 1, -1)")
  CALL OK(MAXVAL(ABS(x(:, 5) - [0.0_DFP, -1.0_DFP, -1.0_DFP])) .LT. tol, &
          "INCREASING: point 5 is (0, -1, -1)")
  CALL OK(MAXVAL(ABS(x(:, 12) - 1.0_DFP)) .LT. tol, &
          "INCREASING: point 12 is (1, 1, 1)")
END BLOCK

END PROGRAM main

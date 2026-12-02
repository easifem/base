!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing EquidistancePoint_Hexahedron and
! EquidistancePoint_Hexahedron_, equally spaced nodes in VEFC order

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: verts(3, 8)

verts = RESHAPE([-1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                 -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])

! Test 1: order 1 gives the 8 vertices of [-1, 1]^3
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistancePoint_Hexahedron(order=1_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 8]), "order 1: shape is (3, 8)")
  CALL OK(MAXVAL(ABS(x - verts)) .LT. tol, "order 1: the 8 vertices")
END BLOCK

! Test 2: order 2, edge nodes follow EdgeConnectivity_Hexahedron
! Edge 1 joins vertices 1 and 2, edge 2 joins 1 and 4,
! edge 3 joins 1 and 5, edge 12 joins 7 and 8
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistancePoint_Hexahedron(order=2_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 27]), "order 2: shape is (3, 27)")
  CALL OK(MAXVAL(ABS(x(:, 1:8) - verts)) .LT. tol, &
          "order 2: vertices first")
  CALL OK(MAXVAL(ABS(x(:, 9) - [0.0_DFP, -1.0_DFP, -1.0_DFP])) .LT. tol, &
          "order 2: node 9 on edge 1")
  CALL OK(MAXVAL(ABS(x(:, 10) - [-1.0_DFP, 0.0_DFP, -1.0_DFP])) .LT. tol, &
          "order 2: node 10 on edge 2")
  CALL OK(MAXVAL(ABS(x(:, 11) - [-1.0_DFP, -1.0_DFP, 0.0_DFP])) .LT. tol, &
          "order 2: node 11 on edge 3")
  CALL OK(MAXVAL(ABS(x(:, 20) - [0.0_DFP, 1.0_DFP, 1.0_DFP])) .LT. tol, &
          "order 2: node 20 on edge 12")
  CALL OK(MAXVAL(ABS(x(:, 27))) .LT. tol, "order 2: node 27 is the centre")
END BLOCK

! Test 3: order 2, face nodes follow FacetConnectivity_Hexahedron
! Faces: back z=-1, front z=1, left x=-1, right x=1,
! bottom y=-1 (vertices 1 2 6 5), top y=1 (vertices 3 4 8 7)
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: expected(3, 6)

  expected = RESHAPE([0, 0, -1, 0, 0, 1, -1, 0, 0, &
                      1, 0, 0, 0, -1, 0, 0, 1, 0], [3, 6])
  x = EquidistancePoint_Hexahedron(order=2_I4B)
  CALL OK(MAXVAL(ABS(x(:, 21:24) - expected(:, 1:4))) .LT. tol, &
          "order 2: nodes 21-24 on back, front, left, right")
  CALL OK(MAXVAL(ABS(x(:, 25:26) - expected(:, 5:6))) .LT. tol, &
          "order 2: node 25 on bottom, node 26 on top")
END BLOCK

! Test 4: orders p=2, q=1, r=1 put one node on each x edge
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: expected(3, 4)

  expected = RESHAPE([0, -1, -1, 0, 1, -1, 0, -1, 1, 0, 1, 1], [3, 4])
  x = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 12]), "p=2,q=1,r=1: shape is (3, 12)")
  CALL OK(MAXVAL(ABS(x(:, 9:12) - expected)) .LT. tol, &
          "p=2,q=1,r=1: nodes 9-12 on edges 1, 6, 9, 12")
END BLOCK

! Test 5: xij maps the nodes to the box [0,2] x [0,1] x [0,3]
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  REAL(DFP) :: xij(3, 8)

  xij(1, :) = (verts(1, :) + 1.0_DFP)
  xij(2, :) = (verts(2, :) + 1.0_DFP) * 0.5_DFP
  xij(3, :) = (verts(3, :) + 1.0_DFP) * 1.5_DFP
  x = EquidistancePoint_Hexahedron(order=2_I4B, xij=xij)
  CALL OK(MAXVAL(ABS(x(:, 1:8) - xij)) .LT. tol, "box: vertices are xij")
  CALL OK(MAXVAL(ABS(x(:, 27) - [1.0_DFP, 0.5_DFP, 1.5_DFP])) .LT. tol, &
          "box: node 27 is the box centre")
END BLOCK

! Test 6: the subroutine writes into a larger array
BLOCK
  REAL(DFP) :: ans(3, 30)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  INTEGER(I4B) :: nrow, ncol

  x = EquidistancePoint_Hexahedron(order=2_I4B)
  CALL EquidistancePoint_Hexahedron_(order=2_I4B, ans=ans, nrow=nrow, &
                                     ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 27, "subroutine: nrow=3, ncol=27")
  CALL OK(MAXVAL(ABS(ans(1:nrow, 1:ncol) - x)) .LT. tol, &
          "subroutine: same points as the function")

  x = EquidistancePoint_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  CALL EquidistancePoint_Hexahedron_(p=2_I4B, q=1_I4B, r=1_I4B, ans=ans, &
                                     nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 12, "subroutine p,q,r: ncol=12")
  CALL OK(MAXVAL(ABS(ans(1:nrow, 1:ncol) - x)) .LT. tol, &
          "subroutine p,q,r: same points as the function")
END BLOCK

! Test 7: order 0 gives the centre of the hexahedron
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)

  x = EquidistancePoint_Hexahedron(order=0_I4B)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 1]), "order 0: shape is (3, 1)")
  CALL OK(MAXVAL(ABS(x)) .LT. tol, "order 0: the centre")
END BLOCK

END PROGRAM main

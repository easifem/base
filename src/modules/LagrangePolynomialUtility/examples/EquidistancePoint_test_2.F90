!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Equidistance points on the default domain and on a given element

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Tetrahedron
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: line of order 2, the end points come first
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = EquidistancePoint(order=2_I4B, elemType=Line)
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 3]), "Line: shape")
  CALL OK(ALL(ABS(ans(1, :) - [-1.0_DFP, 1.0_DFP, 0.0_DFP]) .LT. tol), &
          "Line: end points, then inside points")
END BLOCK

! Test 2: line of order 0, the point is the centre
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: xij(2, 2)
  xij(:, 1) = [0.0_DFP, 2.0_DFP]
  xij(:, 2) = [4.0_DFP, 6.0_DFP]
  ans = EquidistancePoint(order=0_I4B, elemType=Line, xij=xij)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 1]), "Line: shape for order 0")
  CALL OK(ALL(ABS(ans(:, 1) - [2.0_DFP, 4.0_DFP]) .LT. tol), &
          "Line: centre of the segment")
END BLOCK

! Test 3: triangle of order 2, vertices then edge points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = EquidistancePoint(order=2_I4B, elemType=Triangle)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 6]), "Triangle: shape")
  CALL OK(ALL(ABS(ans(1, :) - [0.0_DFP, 1.0_DFP, 0.0_DFP, &
                               0.5_DFP, 0.5_DFP, 0.0_DFP]) .LT. tol), &
          "Triangle: x coordinates")
  CALL OK(ALL(ABS(ans(2, :) - [0.0_DFP, 0.0_DFP, 1.0_DFP, &
                               0.0_DFP, 0.5_DFP, 0.5_DFP]) .LT. tol), &
          "Triangle: y coordinates")
END BLOCK

! Test 4: triangle of order 3 in space, the last point is the centroid
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: xij(3, 3)
  xij(:, 1) = [0.0_DFP, 0.0_DFP, 3.0_DFP]
  xij(:, 2) = [3.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(:, 3) = [0.0_DFP, 3.0_DFP, 0.0_DFP]
  ans = EquidistancePoint(order=3_I4B, elemType=Triangle, xij=xij)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 10]), "Triangle in space: shape")
  CALL OK(ALL(ABS(ans(:, 1:3) - xij) .LT. tol), &
          "Triangle in space: vertices come first")
  CALL OK(ALL(ABS(ans(:, 10) - 1.0_DFP) .LT. tol), &
          "Triangle in space: centroid comes last")
END BLOCK

! Test 5: quadrangle of order 2 on the biunit domain
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = EquidistancePoint(order=2_I4B, elemType=Quadrangle)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 9]), "Quadrangle: shape")
  CALL OK(ALL(ABS(ABS(ans(:, 1:4)) - 1.0_DFP) .LT. tol), &
          "Quadrangle: vertices come first")
  CALL OK(ALL(ABS(SUM(ABS(ans(:, 5:8)), DIM=1) - 1.0_DFP) .LT. tol), &
          "Quadrangle: middle of the edges")
  CALL OK(ALL(ABS(ans(:, 9)) .LT. tol), "Quadrangle: centre comes last")
END BLOCK

! Test 6: tetrahedron of order 1, the points are the vertices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = EquidistancePoint(order=1_I4B, elemType=Tetrahedron)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 4]), "Tetrahedron: shape")
  CALL OK(ALL(ABS(ans * (1.0_DFP - ans)) .LT. tol), &
          "Tetrahedron: coordinates are 0 or 1")
  CALL OK(ALL(ABS(SUM(ans, DIM=2) - 1.0_DFP) .LT. tol), &
          "Tetrahedron: one vertex on each axis")
END BLOCK

! Test 7: hexahedron of order 1, the points are the vertices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = EquidistancePoint(order=1_I4B, elemType=Hexahedron)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 8]), "Hexahedron: shape")
  CALL OK(ALL(ABS(ABS(ans) - 1.0_DFP) .LT. tol), &
          "Hexahedron: coordinates are -1 or 1")
  CALL OK(ALL(ABS(SUM(ans, DIM=2)) .LT. tol), &
          "Hexahedron: points are symmetric")
END BLOCK

! Test 8: a point element returns the given point
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  REAL(DFP) :: xij(2, 1)
  xij(:, 1) = [0.5_DFP, 2.5_DFP]
  ans = EquidistancePoint(order=0_I4B, elemType=Point, xij=xij)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 1]), "Point: shape")
  CALL OK(ALL(ABS(ans - xij) .LT. tol), "Point: same coordinates")
END BLOCK

! Test 9: the number of points is the number of degrees of freedom
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: elems(5), ii, order
  elems = [Line, Triangle, Quadrangle, Tetrahedron, Hexahedron]
  DO ii = 1, SIZE(elems)
    DO order = 1, 3
      ans = EquidistancePoint(order=order, elemType=elems(ii))
      CALL OK(SIZE(ans, 2) .EQ. &
              LagrangeDOF(order=order, elemType=elems(ii)), &
              "Number of points")
    END DO
  END DO
END BLOCK
END PROGRAM main

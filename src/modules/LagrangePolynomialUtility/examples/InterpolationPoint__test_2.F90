!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: InterpolationPoint_ writes the points of a hexahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EquidistancePoint_Hexahedron
USE LagrangePolynomialUtility, ONLY: InterpolationPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: order 1 gives the eight vertices and sets nrow and ncol
BLOCK
  REAL(DFP) :: x(3, 8), verts(3, 8)
  INTEGER(I4B) :: nrow, ncol
  verts = RESHAPE([-1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                   -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])
  x = 99.0_DFP
  CALL InterpolationPoint_(order=1_I4B, elemType=Hexahedron, &
                           ipType=Equidistance, layout="VEFC", &
                           ans=x, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 8_I4B, "order 1: nrow=3, ncol=8")
  CALL OK(MAXVAL(ABS(x - verts)) .LT. tol, "order 1: the vertices")
END BLOCK

! Test 2: a larger array; only ans(1:nrow, 1:ncol) changes
BLOCK
  REAL(DFP) :: x(4, 30)
  REAL(DFP), ALLOCATABLE :: y(:, :)
  INTEGER(I4B) :: nrow, ncol
  x = 99.0_DFP
  CALL InterpolationPoint_(order=2_I4B, elemType=Hexahedron, &
                           ipType=Equidistance, layout="VEFC", &
                           ans=x, nrow=nrow, ncol=ncol)
  y = EquidistancePoint_Hexahedron(order=2_I4B)
  CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 27_I4B, &
          "order 2: nrow=3, ncol=27")
  CALL OK(MAXVAL(ABS(x(1:3, 1:27) - y)) .LT. tol, &
          "order 2: same as EquidistancePoint_Hexahedron")
  CALL OK(ALL(x(4, :) .EQ. 99.0_DFP) .AND. ALL(x(:, 28:30) .EQ. 99.0_DFP), &
          "order 2: other entries unchanged")
END BLOCK

END PROGRAM main

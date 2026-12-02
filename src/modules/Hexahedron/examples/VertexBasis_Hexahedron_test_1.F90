!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing VertexBasis_Hexahedron, trilinear vertex basis on
! [-1, 1]^3

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: VertexBasis_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: verts(3, 8)

verts = RESHAPE([-1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, -1, &
                 -1, -1, 1, 1, -1, 1, 1, 1, 1, -1, 1, 1], [3, 8])

! Test 1: at the vertices the basis is the identity matrix
BLOCK
  REAL(DFP) :: b(8, 8), eye(8, 8)
  INTEGER(I4B) :: ii

  eye = 0.0_DFP
  DO ii = 1, 8
    eye(ii, ii) = 1.0_DFP
  END DO
  b = VertexBasis_Hexahedron(x=verts(1, :), y=verts(2, :), z=verts(3, :))
  CALL OK(MAXVAL(ABS(b - eye)) .LT. tol, "x, y, z: identity at vertices")
  b = VertexBasis_Hexahedron(xij=verts)
  CALL OK(MAXVAL(ABS(b - eye)) .LT. tol, "xij: identity at vertices")
END BLOCK

! Test 2: the 8 functions sum to 1 at any point
BLOCK
  REAL(DFP) :: xij(3, 2), b(2, 8)

  xij(:, 1) = [0.2_DFP, -0.4_DFP, 0.6_DFP]
  xij(:, 2) = [-0.3_DFP, 0.5_DFP, -0.7_DFP]
  b = VertexBasis_Hexahedron(xij=xij)
  CALL OK(MAXVAL(ABS(SUM(b, dim=2) - 1.0_DFP)) .LT. tol, &
          "partition of unity")
  CALL OK(ABS(b(1, 7) - 0.125_DFP * 1.2_DFP * 0.6_DFP * 1.6_DFP) .LT. tol, &
          "vertex 7 at (0.2, -0.4, 0.6) is (1+x)(1+y)(1+z)/8")
END BLOCK

END PROGRAM main

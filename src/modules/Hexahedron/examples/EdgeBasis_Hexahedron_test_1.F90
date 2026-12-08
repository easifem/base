!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing EdgeBasis_Hexahedron, xEdgeBasis_Hexahedron,
! yEdgeBasis_Hexahedron and zEdgeBasis_Hexahedron, Lobatto edge bases

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EdgeBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: xEdgeBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: yEdgeBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: zEdgeBasis_Hexahedron
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: x(3), y(3), z(3)

x = [0.2_DFP, -0.3_DFP, 0.7_DFP]
y = [-0.4_DFP, 0.5_DFP, 0.9_DFP]
z = [0.6_DFP, -0.7_DFP, 0.1_DFP]

! Test 1: x edges with order 2, one function per edge
! Lob2 and Lob3 are the Lobatto polynomials of degree 2 and 3
! Edge 1 is at y=-1, z=-1: Lob2(x) (1 - y) (1 - z) / 4
! Edge 4 is at y=1, z=1: Lob2(x) (1 + y) (1 + z) / 4
BLOCK
  REAL(DFP) :: b(3, 4)

  b = xEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 1) - 0.25_DFP * Lob2(x) * (1.0_DFP - y) &
                     * (1.0_DFP - z))) .LT. tol, "x edge 1")
  CALL OK(MAXVAL(ABS(b(:, 4) - 0.25_DFP * Lob2(x) * (1.0_DFP + y) &
                     * (1.0_DFP + z))) .LT. tol, "x edge 4")
END BLOCK

! Test 2: y edges, edge 2 is at x=1, z=-1
BLOCK
  REAL(DFP) :: b(3, 4)

  b = yEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 2) - 0.25_DFP * Lob2(y) * (1.0_DFP + x) &
                     * (1.0_DFP - z))) .LT. tol, "y edge 2")
END BLOCK

! Test 3: z edges, edge 3 is at x=-1, y=1
BLOCK
  REAL(DFP) :: b(3, 4)

  b = zEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 3) - 0.25_DFP * Lob2(z) * (1.0_DFP - x) &
                     * (1.0_DFP + y))) .LT. tol, "z edge 3")
END BLOCK

! Test 4: a different order on each edge, orders 3, 1, 2, 1
! Edge 1 has L2 and L3, edge 2 has none, edge 3 has L2
BLOCK
  REAL(DFP) :: b(3, 3)

  b = xEdgeBasis_Hexahedron(pe1=3_I4B, pe2=1_I4B, pe3=2_I4B, pe4=1_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 2) - 0.25_DFP * Lob3(x) * (1.0_DFP - y) &
                     * (1.0_DFP - z))) .LT. tol, "x edge 1, L3")
  CALL OK(MAXVAL(ABS(b(:, 3) - 0.25_DFP * Lob2(x) * (1.0_DFP - y) &
                     * (1.0_DFP + z))) .LT. tol, "x edge 3, L2")
END BLOCK

! Test 5: EdgeBasis_Hexahedron picks the axis with dim
BLOCK
  REAL(DFP) :: b(3, 4), c(3, 4)

  b = EdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                           x=x, y=y, z=z, dim=2_I4B)
  c = yEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "dim=2 is yEdgeBasis")
END BLOCK

! Test 6: the Lobatto form gives the same values
BLOCK
  REAL(DFP) :: b(3, 4), c(3, 4)
  REAL(DFP) :: l1(3, 3), l2(3, 3), l3(3, 3)

  l1 = LobattoEvalAll(n=2_I4B, x=x)
  l2 = LobattoEvalAll(n=2_I4B, x=y)
  l3 = LobattoEvalAll(n=2_I4B, x=z)
  b = EdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                           L1=l1, L2=l2, L3=l3, dim=3_I4B)
  c = zEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "Lobatto form, dim=3")
  b = xEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            L1=l1, L2=l2, L3=l3)
  c = xEdgeBasis_Hexahedron(pe1=2_I4B, pe2=2_I4B, pe3=2_I4B, pe4=2_I4B, &
                            x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "Lobatto form, x edges")
END BLOCK

CONTAINS

ELEMENTAL FUNCTION Lob2(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  !! point in [-1, 1]
  REAL(DFP) :: ans
  !! Lobatto polynomial of degree 2
  ans = 1.5_DFP * (t**2 - 1.0_DFP) / SQRT(6.0_DFP)
END FUNCTION Lob2

ELEMENTAL FUNCTION Lob3(t) RESULT(ans)
  REAL(DFP), INTENT(IN) :: t
  !! point in [-1, 1]
  REAL(DFP) :: ans
  !! Lobatto polynomial of degree 3
  ans = 2.5_DFP * (t**3 - t) / SQRT(10.0_DFP)
END FUNCTION Lob3

END PROGRAM main

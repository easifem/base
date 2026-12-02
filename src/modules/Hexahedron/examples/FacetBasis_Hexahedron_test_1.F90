!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing FacetBasis_Hexahedron, xyFacetBasis_Hexahedron,
! yzFacetBasis_Hexahedron and xzFacetBasis_Hexahedron, Lobatto face bases

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: FacetBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: xyFacetBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: xzFacetBasis_Hexahedron
USE HexahedronInterpolationUtility, ONLY: yzFacetBasis_Hexahedron
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: x(3), y(3), z(3)

x = [0.2_DFP, -0.3_DFP, 0.7_DFP]
y = [-0.4_DFP, 0.5_DFP, 0.9_DFP]
z = [0.6_DFP, -0.7_DFP, 0.1_DFP]

! Lob2 and Lob3 are the Lobatto polynomials of degree 2 and 3

! Test 1: xy faces with orders 2, 2, one function per face
! Face z=-1: Lob2(x) Lob2(y) (1 - z) / 2, face z=1: (1 + z) / 2
BLOCK
  REAL(DFP) :: b(3, 2)

  b = xyFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 1) - Lob2(x) * Lob2(y) * 0.5_DFP &
                     * (1.0_DFP - z))) .LT. tol, "xy face z=-1")
  CALL OK(MAXVAL(ABS(b(:, 2) - Lob2(x) * Lob2(y) * 0.5_DFP &
                     * (1.0_DFP + z))) .LT. tol, "xy face z=1")
END BLOCK

! Test 2: yz faces, face x=1 is Lob2(y) Lob2(z) (1 + x) / 2
BLOCK
  REAL(DFP) :: b(3, 2)

  b = yzFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 2) - Lob2(y) * Lob2(z) * 0.5_DFP &
                     * (1.0_DFP + x))) .LT. tol, "yz face x=1")
END BLOCK

! Test 3: xz faces, face y=-1 is Lob2(x) Lob2(z) (1 - y) / 2
BLOCK
  REAL(DFP) :: b(3, 2)

  b = xzFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 1) - Lob2(x) * Lob2(z) * 0.5_DFP &
                     * (1.0_DFP - y))) .LT. tol, "xz face y=-1")
END BLOCK

! Test 4: xy faces with order 3 in x and 2 in y
! The x index is the outer loop: column 2 is Lob3(x) Lob2(y) (1 - z) / 2
BLOCK
  REAL(DFP) :: b(3, 4)

  b = xyFacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 2) - Lob3(x) * Lob2(y) * 0.5_DFP &
                     * (1.0_DFP - z))) .LT. tol, "xy, n1=3, n2=2: column 2")
END BLOCK

! Test 5: FacetBasis_Hexahedron picks the face with dim1 and dim2
BLOCK
  REAL(DFP) :: b(3, 2), c(3, 2)

  b = FacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z, &
                            dim1=2_I4B, dim2=3_I4B)
  c = yzFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "dim1=2, dim2=3 is yzFacetBasis")
END BLOCK

! Test 6: the Lobatto form gives the same values
BLOCK
  REAL(DFP) :: b(3, 2), c(3, 2)
  REAL(DFP) :: l1(3, 3), l2(3, 3), l3(3, 3)

  l1 = LobattoEvalAll(n=2_I4B, x=x)
  l2 = LobattoEvalAll(n=2_I4B, x=y)
  l3 = LobattoEvalAll(n=2_I4B, x=z)
  b = FacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, L1=l1, L2=l2, L3=l3, &
                            dim1=1_I4B, dim2=3_I4B)
  c = xzFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "Lobatto form, dim1=1, dim2=3")
  b = xyFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, L1=l1, L2=l2, L3=l3)
  c = xyFacetBasis_Hexahedron(n1=2_I4B, n2=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "Lobatto form, xy faces")
END BLOCK

! Test 7: n1 is the order along dim1
! dim1=2 (y), dim2=1 (x), n1=3, n2=2: order 3 in y, order 2 in x
! Column 2 is Lob3(y) Lob2(x) (1 - z) / 2
BLOCK
  REAL(DFP) :: b(3, 4)

  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, x=x, y=y, z=z, &
                            dim1=2_I4B, dim2=1_I4B)
  CALL OK(MAXVAL(ABS(b(:, 2) - Lob3(y) * Lob2(x) * 0.5_DFP &
                     * (1.0_DFP - z))) .LT. tol, &
          "dim1=2, dim2=1, n1=3: order 3 along y")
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

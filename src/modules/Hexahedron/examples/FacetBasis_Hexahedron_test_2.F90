!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing FacetBasis_Hexahedron with dim1 larger than dim2,
! n1 is the order along dim1 and n2 the order along dim2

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
REAL(DFP) :: x(3), y(3), z(3), l1(3, 4), l2(3, 4), l3(3, 4)
REAL(DFP) :: xy(3, 4), xz(3, 4), yz(3, 4), b(3, 4)

x = [0.2_DFP, -0.3_DFP, 0.7_DFP]
y = [-0.4_DFP, 0.5_DFP, 0.9_DFP]
z = [0.6_DFP, -0.7_DFP, 0.1_DFP]
l1 = LobattoEvalAll(n=3_I4B, x=x)
l2 = LobattoEvalAll(n=3_I4B, x=y)
l3 = LobattoEvalAll(n=3_I4B, x=z)

! Order 2 along the lower axis and order 3 along the higher axis
xy = xyFacetBasis_Hexahedron(n1=2_I4B, n2=3_I4B, x=x, y=y, z=z)
xz = xzFacetBasis_Hexahedron(n1=2_I4B, n2=3_I4B, x=x, y=y, z=z)
yz = yzFacetBasis_Hexahedron(n1=2_I4B, n2=3_I4B, x=x, y=y, z=z)

! Test 1: from points, order 3 along dim1 and order 2 along dim2
BLOCK
  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, x=x, y=y, z=z, &
                            dim1=2_I4B, dim2=1_I4B)
  CALL OK(MAXVAL(ABS(b - xy)) .LT. tol, "points: dim1=2, dim2=1")

  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, x=x, y=y, z=z, &
                            dim1=3_I4B, dim2=1_I4B)
  CALL OK(MAXVAL(ABS(b - xz)) .LT. tol, "points: dim1=3, dim2=1")

  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, x=x, y=y, z=z, &
                            dim1=3_I4B, dim2=2_I4B)
  CALL OK(MAXVAL(ABS(b - yz)) .LT. tol, "points: dim1=3, dim2=2")
END BLOCK

! Test 2: from Lobatto polynomials
BLOCK
  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, L1=l1, L2=l2, L3=l3, &
                            dim1=2_I4B, dim2=1_I4B)
  CALL OK(MAXVAL(ABS(b - xy)) .LT. tol, "Lobatto: dim1=2, dim2=1")

  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, L1=l1, L2=l2, L3=l3, &
                            dim1=3_I4B, dim2=1_I4B)
  CALL OK(MAXVAL(ABS(b - xz)) .LT. tol, "Lobatto: dim1=3, dim2=1")

  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, L1=l1, L2=l2, L3=l3, &
                            dim1=3_I4B, dim2=2_I4B)
  CALL OK(MAXVAL(ABS(b - yz)) .LT. tol, "Lobatto: dim1=3, dim2=2")
END BLOCK

! Test 3: dim1 lower than dim2 still works
BLOCK
  b = FacetBasis_Hexahedron(n1=2_I4B, n2=3_I4B, x=x, y=y, z=z, &
                            dim1=1_I4B, dim2=2_I4B)
  CALL OK(MAXVAL(ABS(b - xy)) .LT. tol, "points: dim1=1, dim2=2")

  b = FacetBasis_Hexahedron(n1=2_I4B, n2=3_I4B, L1=l1, L2=l2, L3=l3, &
                            dim1=2_I4B, dim2=3_I4B)
  CALL OK(MAXVAL(ABS(b - yz)) .LT. tol, "Lobatto: dim1=2, dim2=3")
END BLOCK

! Test 4: no facet pair matches the axes, the result is zero
BLOCK
  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, x=x, y=y, z=z, &
                            dim1=2_I4B, dim2=2_I4B)
  CALL OK(MAXVAL(ABS(b)) .LT. tol, "points: dim1=dim2 gives zero")

  b = FacetBasis_Hexahedron(n1=3_I4B, n2=2_I4B, L1=l1, L2=l2, L3=l3, &
                            dim1=1_I4B, dim2=4_I4B)
  CALL OK(MAXVAL(ABS(b)) .LT. tol, "Lobatto: dim2=4 gives zero")
END BLOCK

END PROGRAM main

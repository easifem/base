!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing CellBasis_Hexahedron, Lobatto bubble functions inside a
! hexahedron

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: CellBasis_Hexahedron
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: x(3), y(3), z(3)

x = [0.2_DFP, -0.3_DFP, 0.7_DFP]
y = [-0.4_DFP, 0.5_DFP, 0.9_DFP]
z = [0.6_DFP, -0.7_DFP, 0.1_DFP]

! Lob2 and Lob3 are the Lobatto polynomials of degree 2 and 3

! Test 1: orders 2, 2, 2 give one function Lob2(x) Lob2(y) Lob2(z)
BLOCK
  REAL(DFP) :: b(3, 1)

  b = CellBasis_Hexahedron(n1=2_I4B, n2=2_I4B, n3=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 1) - Lob2(x) * Lob2(y) * Lob2(z))) .LT. tol, &
          "orders 2,2,2: Lob2(x) Lob2(y) Lob2(z)")
END BLOCK

! Test 2: orders 3, 2, 2, the x index is the outer loop
! Column 2 is Lob3(x) Lob2(y) Lob2(z)
BLOCK
  REAL(DFP) :: b(3, 2)

  b = CellBasis_Hexahedron(n1=3_I4B, n2=2_I4B, n3=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b(:, 2) - Lob3(x) * Lob2(y) * Lob2(z))) .LT. tol, &
          "orders 3,2,2: column 2 is Lob3(x) Lob2(y) Lob2(z)")
END BLOCK

! Test 3: the Lobatto form gives the same values
BLOCK
  REAL(DFP) :: b(3, 2), c(3, 2)
  REAL(DFP) :: l1(3, 4), l2(3, 3), l3(3, 3)

  l1 = LobattoEvalAll(n=3_I4B, x=x)
  l2 = LobattoEvalAll(n=2_I4B, x=y)
  l3 = LobattoEvalAll(n=2_I4B, x=z)
  b = CellBasis_Hexahedron(n1=3_I4B, n2=2_I4B, n3=2_I4B, L1=l1, L2=l2, &
                           L3=l3)
  c = CellBasis_Hexahedron(n1=3_I4B, n2=2_I4B, n3=2_I4B, x=x, y=y, z=z)
  CALL OK(MAXVAL(ABS(b - c)) .LT. tol, "Lobatto form, orders 3,2,2")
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

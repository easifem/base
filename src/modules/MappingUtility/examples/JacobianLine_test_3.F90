!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Jacobian functions with short names, wrong names and no xij
!
! Only the first letter of a name counts. A wrong name, or a missing
! xij, gives 0.

PROGRAM main
USE GlobalData, ONLY: DFP
USE MappingUtility, ONLY: JacobianHexahedron
USE MappingUtility, ONLY: JacobianLine
USE MappingUtility, ONLY: JacobianQuadrangle
USE MappingUtility, ONLY: JacobianTetrahedron
USE MappingUtility, ONLY: JacobianTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: line
BLOCK
  REAL(DFP), PARAMETER :: xij(1, 2) = RESHAPE([1.0_DFP, 6.0_DFP], [1, 2])

  CALL OK(ABS(JacobianLine("U", "B") - 2.0_DFP) .LT. tol, "line: U to B")
  CALL OK(ABS(JacobianLine("b", "l", xij) - 2.5_DFP) .LT. tol, &
          "line: b to l")
  CALL OK(ABS(JacobianLine("L", "U", xij) - 0.2_DFP) .LT. tol, &
          "line: L to U")
  CALL OK(ABS(JacobianLine("L", "L") - 1.0_DFP) .LT. tol, &
          "line: L to L")
  CALL OK(JacobianLine("L", "U") .EQ. 0.0_DFP, "line: xij is missing")
  CALL OK(JacobianLine("U", "X", xij) .EQ. 0.0_DFP, "line: wrong name")
END BLOCK

! Test 2: triangle, with area 3
BLOCK
  REAL(DFP), PARAMETER :: xij(2, 3) = RESHAPE( &
                          [0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
                           0.0_DFP, 3.0_DFP], [2, 3])

  CALL OK(ABS(JacobianTriangle("U", "B") - 4.0_DFP) .LT. tol, &
          "triangle: U to B")
  CALL OK(ABS(JacobianTriangle("U", "T", xij) - 6.0_DFP) .LT. tol, &
          "triangle: U to T")
  CALL OK(ABS(JacobianTriangle("T", "B", xij) - 2.0_DFP / 3.0_DFP) &
          .LT. tol, "triangle: T to B")
  CALL OK(ABS(JacobianTriangle("T", "T") - 1.0_DFP) .LT. tol, &
          "triangle: T to T")
  CALL OK(JacobianTriangle("UNIT", "TRIANGLE") .EQ. 0.0_DFP, &
          "triangle: xij is missing")
  CALL OK(JacobianTriangle("X", "X") .EQ. 0.0_DFP, "triangle: wrong name")
END BLOCK

! Test 3: quadrangle, with area 6
BLOCK
  REAL(DFP), PARAMETER :: xij(2, 4) = RESHAPE( &
                          [0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
                           2.0_DFP, 3.0_DFP, 0.0_DFP, 3.0_DFP], [2, 4])

  CALL OK(ABS(JacobianQuadrangle("B", "U") - 0.25_DFP) .LT. tol, &
          "quadrangle: B to U")
  CALL OK(ABS(JacobianQuadrangle("B", "Q", xij) - 1.5_DFP) .LT. tol, &
          "quadrangle: B to Q")
  CALL OK(ABS(JacobianQuadrangle("Q", "U", xij) - 1.0_DFP / 6.0_DFP) &
          .LT. tol, "quadrangle: Q to U")
  CALL OK(ABS(JacobianQuadrangle("Q", "Q") - 1.0_DFP) .LT. tol, &
          "quadrangle: Q to Q")
  CALL OK(JacobianQuadrangle("Q", "U") .EQ. 0.0_DFP, &
          "quadrangle: xij is missing")
  CALL OK(JacobianQuadrangle("B", "X") .EQ. 0.0_DFP, &
          "quadrangle: wrong name")
END BLOCK

! Test 4: tetrahedron, with volume 4
BLOCK
  REAL(DFP) :: xij(3, 4)

  xij = 0.0_DFP
  xij(1, 2) = 2.0_DFP
  xij(2, 3) = 3.0_DFP
  xij(3, 4) = 4.0_DFP

  CALL OK(ABS(JacobianTetrahedron("U", "B") - 8.0_DFP) .LT. tol, &
          "tetrahedron: U to B")
  CALL OK(ABS(JacobianTetrahedron("b", "t", xij) - 3.0_DFP) .LT. tol, &
          "tetrahedron: b to t")
  CALL OK(ABS(JacobianTetrahedron("T", "U", xij) - 1.0_DFP / 24.0_DFP) &
          .LT. tol, "tetrahedron: T to U")
  CALL OK(ABS(JacobianTetrahedron("T", "T") - 1.0_DFP) .LT. tol, &
          "tetrahedron: T to T")
  CALL OK(JacobianTetrahedron("U", "T") .EQ. 0.0_DFP, &
          "tetrahedron: xij is missing")
  CALL OK(JacobianTetrahedron("X", "U") .EQ. 0.0_DFP, &
          "tetrahedron: wrong name")
END BLOCK

! Test 5: hexahedron, a box with volume 24
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(:, 3) = [2.0_DFP, 3.0_DFP, 0.0_DFP]
  xij(:, 4) = [0.0_DFP, 3.0_DFP, 0.0_DFP]
  xij(1:2, 5:8) = xij(1:2, 1:4)
  xij(3, 5:8) = 4.0_DFP

  CALL OK(ABS(JacobianHexahedron("U", "B") - 8.0_DFP) .LT. tol, &
          "hexahedron: U to B")
  CALL OK(ABS(JacobianHexahedron("B", "H", xij) - 3.0_DFP) .LT. tol, &
          "hexahedron: B to H")
  CALL OK(ABS(JacobianHexahedron("H", "U", xij) - 1.0_DFP / 24.0_DFP) &
          .LT. tol, "hexahedron: H to U")
  CALL OK(ABS(JacobianHexahedron("H", "H") - 1.0_DFP) .LT. tol, &
          "hexahedron: H to H")
  CALL OK(JacobianHexahedron("H", "B") .EQ. 0.0_DFP, &
          "hexahedron: xij is missing")
  CALL OK(JacobianHexahedron("U", "X") .EQ. 0.0_DFP, &
          "hexahedron: wrong name")
END BLOCK
END PROGRAM main

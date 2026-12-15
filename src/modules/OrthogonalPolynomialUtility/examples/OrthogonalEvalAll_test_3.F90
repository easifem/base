!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: OrthogonalEvalAll on unit quadrangle and unit hexahedron

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: unit quadrangle, the basis uses coordinates in [-1, 1]
BLOCK
  REAL(DFP) :: xij(2, 2), s(2), t(2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  xij(1, :) = [0.1_DFP, 0.8_DFP]
  xij(2, :) = [0.6_DFP, 0.3_DFP]
  s = 2.0_DFP * xij(1, :) - 1.0_DFP
  t = 2.0_DFP * xij(2, :) - 1.0_DFP
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Quadrangle, xij=xij, &
                          domainName="UNIT", basisType=poly%Legendre)
  CALL OK(ALL(ABS(ans(:, 2) - s) .LT. tol), "unit quadrangle: x")
  CALL OK(ALL(ABS(ans(:, 3) - t) .LT. tol), "unit quadrangle: y")
  CALL OK(ALL(ABS(ans(:, 4) - s * t) .LT. tol), "unit quadrangle: x y")
END BLOCK

! Test 2: unit hexahedron, the basis uses coordinates in [-1, 1]
BLOCK
  REAL(DFP) :: xij(3, 1), t(3)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  xij(:, 1) = [0.1_DFP, 0.6_DFP, 0.8_DFP]
  t = 2.0_DFP * xij(:, 1) - 1.0_DFP
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Hexahedron, xij=xij, &
                          domainName="UNIT", basisType=poly%Legendre)
  CALL OK(ABS(ans(1, 2) - t(1)) .LT. tol, "unit hexahedron: x")
  CALL OK(ABS(ans(1, 3) - t(2)) .LT. tol, "unit hexahedron: y")
  CALL OK(ABS(ans(1, 5) - t(3)) .LT. tol, "unit hexahedron: z")
END BLOCK

END PROGRAM main

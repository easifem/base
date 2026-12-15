!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: OrthogonalGradientEvalAll on unit quadrangle and unit hexahedron

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! On the unit domain the basis uses s = 2 x - 1, so d/dx = 2 d/ds.

! Test 1: unit quadrangle, basis 1, s, t, s t
BLOCK
  REAL(DFP) :: xij(2, 2), s(2), t(2)
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  xij(1, :) = [0.1_DFP, 0.8_DFP]
  xij(2, :) = [0.6_DFP, 0.3_DFP]
  s = 2.0_DFP * xij(1, :) - 1.0_DFP
  t = 2.0_DFP * xij(2, :) - 1.0_DFP
  ans = OrthogonalGradientEvalAll(order=1_I4B, elemType=Quadrangle, &
                                  xij=xij, domainName="UNIT", &
                                  basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 4, 2]), "unit quadrangle: shape")
  CALL OK(ALL(ABS(ans(:, 1, :)) .LT. tol), "unit quadrangle: grad 1")
  CALL OK(ALL(ABS(ans(:, 2, 1) - 2.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(:, 2, 2)) .LT. tol), "unit quadrangle: grad s")
  CALL OK(ALL(ABS(ans(:, 3, 1)) .LT. tol) .AND. &
          ALL(ABS(ans(:, 3, 2) - 2.0_DFP) .LT. tol), &
          "unit quadrangle: grad t")
  CALL OK(ALL(ABS(ans(:, 4, 1) - 2.0_DFP * t) .LT. tol) .AND. &
          ALL(ABS(ans(:, 4, 2) - 2.0_DFP * s) .LT. tol), &
          "unit quadrangle: grad s t")
END BLOCK

! Test 2: unit hexahedron, the linear functions along x, y and z
BLOCK
  REAL(DFP) :: xij(3, 1)
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  xij(:, 1) = [0.1_DFP, 0.6_DFP, 0.8_DFP]
  ans = OrthogonalGradientEvalAll(order=1_I4B, elemType=Hexahedron, &
                                  xij=xij, domainName="UNIT", &
                                  basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 8, 3]), "unit hexahedron: shape")
  CALL OK(ALL(ABS(ans(1, 2, :) - [2.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "unit hexahedron: grad s")
  CALL OK(ALL(ABS(ans(1, 3, :) - [0.0_DFP, 2.0_DFP, 0.0_DFP]) .LT. tol), &
          "unit hexahedron: grad t")
  CALL OK(ALL(ABS(ans(1, 5, :) - [0.0_DFP, 0.0_DFP, 2.0_DFP]) .LT. tol), &
          "unit hexahedron: grad r")
END BLOCK

END PROGRAM main

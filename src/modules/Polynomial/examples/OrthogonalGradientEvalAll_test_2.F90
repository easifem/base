!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: OrthogonalGradientEvalAll on line, quadrangle and triangle

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE GlobalData, ONLY: Triangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalGradientEvalAll
USE OrthogonalPolynomialUtility, ONLY: OrthogonalGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: unit line, the derivative is with respect to the unit coordinate
BLOCK
  REAL(DFP) :: xij(1, 3), t(3)
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  xij(1, :) = [0.0_DFP, 0.3_DFP, 1.0_DFP]
  t = 2.0_DFP * xij(1, :) - 1.0_DFP
  ans = OrthogonalGradientEvalAll(order=2_I4B, elemType=Line, xij=xij, &
                              domainName="UNIT", basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3, 1]), "unit line: shape")
  CALL OK(ALL(ABS(ans(:, 1, 1)) .LT. tol), "unit line: degree 0")
  CALL OK(ALL(ABS(ans(:, 2, 1) - 2.0_DFP) .LT. tol), "unit line: degree 1")
  CALL OK(ALL(ABS(ans(:, 3, 1) - 6.0_DFP * t) .LT. tol), &
          "unit line: degree 2")
END BLOCK

! Test 2: biunit quadrangle, basis 1, x, y, x y
BLOCK
  REAL(DFP) :: xij(2, 3), x(3), y(3)
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  x = [-0.5_DFP, 0.2_DFP, 1.0_DFP]
  y = [0.7_DFP, -0.1_DFP, 0.4_DFP]
  xij(1, :) = x
  xij(2, :) = y
  ans = OrthogonalGradientEvalAll(order=1_I4B, elemType=Quadrangle, &
                                  xij=xij, domainName="BIUNIT", &
                                  basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 4, 2]), "quadrangle: shape")
  CALL OK(ALL(ABS(ans(:, 1, :)) .LT. tol), "quadrangle: grad 1")
  CALL OK(ALL(ABS(ans(:, 2, 1) - 1.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(:, 2, 2)) .LT. tol), "quadrangle: grad x")
  CALL OK(ALL(ABS(ans(:, 3, 1)) .LT. tol) .AND. &
          ALL(ABS(ans(:, 3, 2) - 1.0_DFP) .LT. tol), "quadrangle: grad y")
  CALL OK(ALL(ABS(ans(:, 4, 1) - y) .LT. tol) .AND. &
          ALL(ABS(ans(:, 4, 2) - x) .LT. tol), "quadrangle: grad x y")
END BLOCK

! Test 3: unit triangle, basis 1, 3 y - 1, 2 x + y - 1
BLOCK
  REAL(DFP) :: xij(2, 2)
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  xij(1, :) = [0.2_DFP, 0.5_DFP]
  xij(2, :) = [0.3_DFP, 0.1_DFP]
  ans = OrthogonalGradientEvalAll(order=1_I4B, elemType=Triangle, &
                                  xij=xij, domainName="UNIT", &
                                  basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3, 2]), "unit triangle: shape")
  CALL OK(ALL(ABS(ans(:, 1, :)) .LT. tol), "unit triangle: function 1")
  CALL OK(ALL(ABS(ans(:, 2, 1)) .LT. tol) .AND. &
          ALL(ABS(ans(:, 2, 2) - 3.0_DFP) .LT. tol), &
          "unit triangle: function 2")
  CALL OK(ALL(ABS(ans(:, 3, 1) - 2.0_DFP) .LT. tol) .AND. &
          ALL(ABS(ans(:, 3, 2) - 1.0_DFP) .LT. tol), &
          "unit triangle: function 3")
END BLOCK

! Test 4: the subroutine returns the size of the filled block
BLOCK
  REAL(DFP) :: xij(2, 2), buf(5, 12, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  xij(1, :) = [0.1_DFP, 0.5_DFP]
  xij(2, :) = [-0.6_DFP, 0.2_DFP]
  buf = -99.0_DFP
  CALL OrthogonalGradientEvalAll_(order=2_I4B, elemType=Quadrangle, &
                                  xij=xij, domainName="BIUNIT", &
                                  basisType=poly%Monomial, ans=buf, &
                                  dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. 2 .AND. dim2 .EQ. 9 .AND. dim3 .EQ. 2, &
          "subroutine: dim1, dim2 and dim3")
  CALL OK(ALL(ABS(buf(1:dim1, 9, 1) - 2.0_DFP * xij(1, :) &
                  * xij(2, :)**2) .LT. tol), "subroutine: last column")
  CALL OK(ALL(buf(dim1 + 1:, :, :) .EQ. -99.0_DFP) .AND. &
          ALL(buf(:, dim2 + 1:, :) .EQ. -99.0_DFP) .AND. &
          ALL(buf(:, :, dim3 + 1:) .EQ. -99.0_DFP), &
          "subroutine: the rest of the buffer is unchanged")
END BLOCK

END PROGRAM main

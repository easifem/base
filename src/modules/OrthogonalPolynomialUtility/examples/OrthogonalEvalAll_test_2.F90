!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: OrthogonalEvalAll on line, quadrangle and hexahedron

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Quadrangle
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll
USE OrthogonalPolynomialUtility, ONLY: OrthogonalEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: line, the routine maps points of the unit line to [-1, 1]
BLOCK
  REAL(DFP) :: xij(1, 3), t(3)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  xij(1, :) = [0.0_DFP, 0.3_DFP, 1.0_DFP]
  t = 2.0_DFP * xij(1, :) - 1.0_DFP
  ans = OrthogonalEvalAll(order=2_I4B, elemType=Line, xij=xij, &
                          domainName="UNIT", basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 3]), "unit line: shape")
  CALL OK(ALL(ABS(ans(:, 2) - t) .LT. tol), "unit line: degree 1")
  CALL OK(ALL(ABS(ans(:, 3) - 0.5_DFP * (3.0_DFP * t**2 - 1.0_DFP)) &
              .LT. tol), "unit line: degree 2")
END BLOCK

! Test 2: line, ultraspherical family with lambda
BLOCK
  REAL(DFP) :: xij(1, 2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  xij(1, :) = [-0.5_DFP, 0.25_DFP]
  ans = OrthogonalEvalAll(order=2_I4B, elemType=Line, xij=xij, &
                          domainName="BIUNIT", &
                          basisType=poly%Ultraspherical, lambda=1.0_DFP)
  CALL OK(ALL(ABS(ans(:, 3) - (4.0_DFP * xij(1, :)**2 - 1.0_DFP)) &
              .LT. tol), "line, ultraspherical: degree 2")
END BLOCK

! Test 3: quadrangle, the x degree varies fastest
BLOCK
  REAL(DFP) :: xij(2, 3), x(3), y(3)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  x = [-0.5_DFP, 0.2_DFP, 1.0_DFP]
  y = [0.7_DFP, -0.1_DFP, 0.4_DFP]
  xij(1, :) = x
  xij(2, :) = y
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Quadrangle, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 4]), "quadrangle: shape")
  CALL OK(ALL(ABS(ans(:, 1) - 1.0_DFP) .LT. tol), "quadrangle: 1")
  CALL OK(ALL(ABS(ans(:, 2) - x) .LT. tol), "quadrangle: x")
  CALL OK(ALL(ABS(ans(:, 3) - y) .LT. tol), "quadrangle: y")
  CALL OK(ALL(ABS(ans(:, 4) - x * y) .LT. tol), "quadrangle: x y")
END BLOCK

! Test 4: hexahedron, degrees vary fastest in x, then y, then z
BLOCK
  REAL(DFP) :: xij(3, 2), x(2), y(2), z(2)
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  x = [-0.5_DFP, 0.2_DFP]
  y = [0.7_DFP, -0.1_DFP]
  z = [0.3_DFP, 0.9_DFP]
  xij(1, :) = x
  xij(2, :) = y
  xij(3, :) = z
  ans = OrthogonalEvalAll(order=1_I4B, elemType=Hexahedron, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Legendre)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 8]), "hexahedron: shape")
  CALL OK(ALL(ABS(ans(:, 2) - x) .LT. tol), "hexahedron: x")
  CALL OK(ALL(ABS(ans(:, 3) - y) .LT. tol), "hexahedron: y")
  CALL OK(ALL(ABS(ans(:, 5) - z) .LT. tol), "hexahedron: z")
  CALL OK(ALL(ABS(ans(:, 8) - x * y * z) .LT. tol), "hexahedron: x y z")
END BLOCK

! Test 5: the subroutine returns the size of the filled block
BLOCK
  REAL(DFP) :: xij(2, 2), buf(5, 12)
  INTEGER(I4B) :: nrow, ncol

  xij(1, :) = [0.1_DFP, 0.5_DFP]
  xij(2, :) = [-0.6_DFP, 0.2_DFP]
  buf = -99.0_DFP
  CALL OrthogonalEvalAll_(order=2_I4B, elemType=Quadrangle, xij=xij, &
                          domainName="BIUNIT", basisType=poly%Monomial, &
                          ans=buf, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 9, "subroutine: nrow and ncol")
  CALL OK(ALL(ABS(buf(1:nrow, 9) - (xij(1, :) * xij(2, :))**2) &
              .LT. tol), "subroutine: last column")
  CALL OK(ALL(buf(nrow + 1:, :) .EQ. -99.0_DFP) .AND. &
          ALL(buf(:, ncol + 1:) .EQ. -99.0_DFP), &
          "subroutine: the rest of the buffer is unchanged")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: OrthogonalGradientEvalAll with higher order element names

PROGRAM main
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point
USE OrthogonalPolynomialUtility, ONLY: OrthogonalGradientEvalAll
USE OrthogonalPolynomialUtility, ONLY: OrthogonalGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: Line3 gives the same gradients as Line
BLOCK
  REAL(DFP) :: xij(1, 3)
  REAL(DFP), ALLOCATABLE :: g1(:, :, :), g2(:, :, :)

  xij(1, :) = [-0.7_DFP, 0.1_DFP, 0.6_DFP]

  g1 = OrthogonalGradientEvalAll(order=3_I4B, elemType=Line, xij=xij, &
                            domainName="BIUNIT", basisType=poly%Legendre)
  g2 = OrthogonalGradientEvalAll(order=3_I4B, elemType=Line3, xij=xij, &
                            domainName="BIUNIT", basisType=poly%Legendre)

  CALL OK(ALL(SHAPE(g2) .EQ. [3, 4, 1]), "Line3: shape")
  CALL OK(MAXVAL(ABS(g1 - g2)) .LT. tol, "Line3 equals Line")
END BLOCK

! Test 2: Hexahedron27 gives the same gradients as Hexahedron
BLOCK
  REAL(DFP) :: xij(3, 2)
  REAL(DFP), ALLOCATABLE :: g1(:, :, :), g2(:, :, :)

  xij(:, 1) = [0.1_DFP, -0.4_DFP, 0.8_DFP]
  xij(:, 2) = [-0.6_DFP, 0.3_DFP, -0.2_DFP]

  g1 = OrthogonalGradientEvalAll(order=2_I4B, elemType=Hexahedron, &
           xij=xij, domainName="BIUNIT", basisType=poly%Legendre)
  g2 = OrthogonalGradientEvalAll(order=2_I4B, elemType=Hexahedron27, &
           xij=xij, domainName="BIUNIT", basisType=poly%Legendre)

  CALL OK(ALL(SHAPE(g2) .EQ. [2, 27, 3]), "Hexahedron27: shape")
  CALL OK(MAXVAL(ABS(g1 - g2)) .LT. tol, &
          "Hexahedron27 equals Hexahedron")
END BLOCK

! Test 3: an unsupported element gives sizes 0 (an error is printed)
BLOCK
  REAL(DFP) :: xij(1, 2), ans(2, 2, 1)
  REAL(DFP), ALLOCATABLE :: g(:, :, :)
  INTEGER(I4B) :: dim1, dim2, dim3

  xij(1, :) = [0.0_DFP, 0.5_DFP]

  CALL OrthogonalGradientEvalAll_(order=1_I4B, elemType=Point, xij=xij, &
                      domainName="BIUNIT", basisType=poly%Legendre, &
                      ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(dim1 .EQ. 0 .AND. dim2 .EQ. 0 .AND. dim3 .EQ. 0, &
          "Point: dim1 = dim2 = dim3 = 0")

  g = OrthogonalGradientEvalAll(order=1_I4B, elemType=Point, xij=xij, &
                                domainName="BIUNIT", &
                                basisType=poly%Legendre)
  CALL OK(SIZE(g) .EQ. 0, "Point: empty result")
END BLOCK

END PROGRAM main

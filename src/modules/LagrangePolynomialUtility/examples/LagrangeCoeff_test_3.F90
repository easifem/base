!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeCoeff for prisms and pyramids
!
! V C = I, where V is the Vandermonde matrix. For a pyramid, V holds the
! orthogonal basis at the points.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeCoeff
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE PyramidInterpolationUtility, ONLY: OrthogonalBasis_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6)

xij = RESHAPE([0, 0, -1, 1, 0, -1, 0, 1, -1, &
               0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])

! Test 1: one polynomial of a prism, V c = e_1
BLOCK
  REAL(DFP) :: c(6), v(6, 6)
  c = LagrangeCoeff(order=1_I4B, elemType=Prism, i=1_I4B, xij=xij)
  v = LagrangeVandermonde(order=1_I4B, xij=xij, elemType=Prism)
  CALL OK(ALL(ABS(MATMUL(v, c) - [1, 0, 0, 0, 0, 0]) .LT. 1.0E-10_DFP), &
          "Prism, one polynomial: V c = e_1")
END BLOCK

! Test 2: all polynomials of a prism, V C = I
BLOCK
  REAL(DFP) :: c(6, 6), v(6, 6), eye(6, 6)
  INTEGER(I4B) :: ii
  c = LagrangeCoeff(order=1_I4B, elemType=Prism, xij=xij)
  v = LagrangeVandermonde(order=1_I4B, xij=xij, elemType=Prism)
  eye = 0.0_DFP
  DO ii = 1, 6
    eye(ii, ii) = 1.0_DFP
  END DO
  CALL OK(ALL(ABS(MATMUL(v, c) - eye) .LT. 1.0E-10_DFP), &
          "Prism, all polynomials: V C = I")
END BLOCK

! Test 3: a pyramid, V C = I, where V is the orthogonal basis
BLOCK
  REAL(DFP) :: c(5, 5), v(5, 5), xp(3, 5), c1(5)
  INTEGER(I4B) :: ii
  xp = RefCoord_Pyramid("BIUNIT")
  c = LagrangeCoeff(order=1_I4B, elemType=Pyramid, xij=xp)
  c1 = LagrangeCoeff(order=1_I4B, elemType=Pyramid, i=2_I4B, xij=xp)
  CALL OK(ALL(ABS(c1 - c(:, 2)) .LT. 1.0E-10_DFP), &
          "Pyramid, one function: column of C")
  v = MATMUL(OrthogonalBasis_Pyramid(order=1_I4B, xij=xp, &
                                     refPyramid="BIUNIT"), c)
  DO ii = 1, 5
    v(ii, ii) = v(ii, ii) - 1.0_DFP
  END DO
  CALL OK(ALL(ABS(v) .LT. 1.0E-10_DFP), "Pyramid, all functions: V C = I")
END BLOCK

END PROGRAM main

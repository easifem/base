!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeGradientEvalAll for prisms and pyramids
!
! For an order 1 prism, the gradient of the first polynomial
! (1 - x - y)(1 - z) is (-(1 - z), -(1 - z), -(1 - x - y)).
! Pyramids are not supported yet; they give zeros and print an error to
! stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6), x(3, 2)

xij = RESHAPE([0, 0, 0, 1, 0, 0, 0, 1, 0, &
               0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])
x = RESHAPE([0.2_DFP, 0.2_DFP, 0.0_DFP, 0.1_DFP, 0.3_DFP, 0.5_DFP], [3, 2])

! Test 1: gradients of the order 1 prism polynomials
BLOCK
  REAL(DFP) :: ans(2, 6, 3), expected(3)
  ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Prism, x=x, &
                                xij=xij, domainName="UNIT")
  expected = [-(1.0_DFP - x(3, 2)), -(1.0_DFP - x(3, 2)), &
              -(1.0_DFP - x(1, 2) - x(2, 2))]
  CALL OK(ALL(ABS(ans(2, 1, :) - expected) .LT. 1.0E-10_DFP), &
          "Prism: gradient of the first polynomial")
  CALL OK(ALL(ABS(SUM(ans, dim=2)) .LT. 1.0E-10_DFP), &
          "Prism: gradients sum to zero")
END BLOCK

! Test 2: gradients are zeros for a pyramid
BLOCK
  REAL(DFP) :: ans(2, 5, 3), xij5(3, 5)
  xij5 = xij(:, 1:5)
  ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Pyramid, x=x, &
                                xij=xij5, domainName="BIUNIT")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "Pyramid gradients: zeros")
END BLOCK

END PROGRAM main

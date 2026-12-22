!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeGradientEvalAll for prisms and pyramids
!
! For an order 1 prism, the gradient of the first polynomial
! (1 - x - y)(1 - z) is (-(1 - z), -(1 - z), -(1 - x - y)).
! Pyramids give the same gradients as LagrangeGradientEvalAll_Pyramid.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll
USE PyramidInterpolationUtility, ONLY: LagrangeGradientEvalAll_Pyramid
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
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

! Test 2: a pyramid gives the gradients of the pyramid routine
BLOCK
  REAL(DFP) :: ans(2, 5, 3), want(2, 5, 3), xp(3, 5), coeff(6, 6)
  CHARACTER(6), PARAMETER :: names(2) = ["UNIT  ", "BIUNIT"]
  INTEGER(I4B) :: ii
  DO ii = 1, 2
    xp = RefCoord_Pyramid(TRIM(names(ii)))
    want = LagrangeGradientEvalAll_Pyramid(order=1_I4B, x=x, xij=xp, &
                                        refPyramid=TRIM(names(ii)))
    ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Pyramid, x=x, &
                                  xij=xp, domainName=TRIM(names(ii)))
    CALL OK(ALL(ABS(ans - want) .LT. 1.0E-10_DFP), &
            "Pyramid gradients, "//names(ii))

    ! a coeff array larger than needed, filled and then used
    ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Pyramid, x=x, &
                                  xij=xp, domainName=TRIM(names(ii)), &
                                  coeff=coeff, firstCall=.TRUE.)
    ans = LagrangeGradientEvalAll(order=1_I4B, elemType=Pyramid, x=x, &
                                  xij=xp, domainName=TRIM(names(ii)), &
                                  coeff=coeff, firstCall=.FALSE.)
    CALL OK(ALL(ABS(ans - want) .LT. 1.0E-10_DFP), &
            "Pyramid gradients with coeff, "//names(ii))
  END DO
END BLOCK

END PROGRAM main

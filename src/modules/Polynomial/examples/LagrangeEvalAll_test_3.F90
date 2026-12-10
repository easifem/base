!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeEvalAll returns zeros for prisms and pyramids, which
! are not supported yet

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6), x(3, 2)

xij = RESHAPE([0, 0, -1, 1, 0, -1, 0, 1, -1, &
               0, 0, 1, 1, 0, 1, 0, 1, 1], [3, 6])
x = RESHAPE([0.2_DFP, 0.2_DFP, 0.0_DFP, 0.1_DFP, 0.3_DFP, 0.5_DFP], [3, 2])

! Test 1: values are zeros for a prism
BLOCK
  REAL(DFP) :: ans(2, 6)
  ans = LagrangeEvalAll(order=1_I4B, elemType=Prism, x=x, xij=xij, &
                        domainName="UNIT")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "Prism values: zeros")
END BLOCK

! Test 2: values are zeros for a pyramid
BLOCK
  REAL(DFP) :: ans(2, 5), xij5(3, 5)
  xij5 = xij(:, 1:5)
  ans = LagrangeEvalAll(order=1_I4B, elemType=Pyramid, x=x, xij=xij5, &
                        domainName="BIUNIT")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "Pyramid values: zeros")
END BLOCK

END PROGRAM main

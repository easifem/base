!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeEvalAll on a point gives the value 1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll
USE LagrangePolynomialUtility, ONLY: LagrangeEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: reproducer of the issue, one evaluation point
BLOCK
  REAL(DFP) :: xij(1, 1), ans(1, 1)
  xij = 0.0_DFP
  ans = LagrangeEvalAll(order=0_I4B, elemType=Point, x=xij, xij=xij, &
                        domainName="UNIT")
  CALL OK(ans(1, 1) .EQ. 1.0_DFP, "one point: value is 1")
END BLOCK

! Test 2: three evaluation points, the subroutine sets the sizes
BLOCK
  REAL(DFP) :: xij(1, 1), x(1, 3), ans(3, 1), coeff(1, 1)
  INTEGER(I4B) :: nrow, ncol
  xij = 0.0_DFP
  x(1, :) = [0.0_DFP, 0.5_DFP, 1.0_DFP]
  ans = -9.0_DFP
  coeff = -9.0_DFP
  CALL LagrangeEvalAll_(order=0_I4B, elemType=Point, x=x, xij=xij, &
                        ans=ans, nrow=nrow, ncol=ncol, domainName="UNIT", &
                        coeff=coeff)
  CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 1_I4B, &
          "three points: nrow=3, ncol=1")
  CALL OK(ALL(ans .EQ. 1.0_DFP), "three points: values are 1")
  CALL OK(coeff(1, 1) .EQ. 1.0_DFP, "three points: coeff is 1")
END BLOCK

END PROGRAM main

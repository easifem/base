!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeGradientEvalAll on a point gives the gradient 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll
USE LagrangePolynomialUtility, ONLY: LagrangeGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns zeros
BLOCK
  REAL(DFP) :: xij(1, 1), x(1, 2), ans(2, 1, 1)
  xij = 0.0_DFP
  x(1, :) = [0.0_DFP, 1.0_DFP]
  ans = LagrangeGradientEvalAll(order=0_I4B, elemType=Point, x=x, &
                                xij=xij, domainName="UNIT")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "function: gradients are 0")
END BLOCK

! Test 2: the subroutine sets the sizes and the values
BLOCK
  REAL(DFP) :: xij(1, 1), x(1, 2), ans(2, 1, 1)
  INTEGER(I4B) :: dim1, dim2, dim3
  xij = 0.0_DFP
  x(1, :) = [0.0_DFP, 1.0_DFP]
  ans = -9.0_DFP
  CALL LagrangeGradientEvalAll_(order=0_I4B, elemType=Point, x=x, &
                                xij=xij, ans=ans, dim1=dim1, dim2=dim2, &
                                dim3=dim3, domainName="UNIT")
  CALL OK(dim1 .EQ. 2_I4B .AND. dim2 .EQ. 1_I4B .AND. dim3 .EQ. 1_I4B, &
          "subroutine: dim1=2, dim2=1, dim3=1")
  CALL OK(ALL(ans .EQ. 0.0_DFP), "subroutine: gradients are 0")
END BLOCK

END PROGRAM main

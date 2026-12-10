!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeGradientEvalAll_Prism returns zeros, not implemented
!
! An error message goes to stderr in each test.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: LagrangeGradientEvalAll_Prism
USE PrismInterpolationUtility, ONLY: LagrangeGradientEvalAll_Prism_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6), x(3, 2)

xij = RESHAPE(REAL([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                    0, 0, 1, 1, 0, 1, 0, 1, 1], DFP), [3, 6])
x = 0.25_DFP

! Test 1: function form
BLOCK
  REAL(DFP) :: ans(2, 6, 3)
  ans = LagrangeGradientEvalAll_Prism(order=1_I4B, x=x, xij=xij)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "gradients are zeros")
END BLOCK

! Test 2: subroutine form
BLOCK
  REAL(DFP) :: ans(2, 6, 3)
  INTEGER(I4B) :: dim1, dim2, dim3
  ans = -7.0_DFP
  dim1 = -7
  dim2 = -7
  dim3 = -7
  CALL LagrangeGradientEvalAll_Prism_(order=1_I4B, x=x, xij=xij, ans=ans, &
                                      dim1=dim1, dim2=dim2, dim3=dim3)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. 0), "dim1, dim2 and dim3 are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "ans is unchanged")
END BLOCK

END PROGRAM main

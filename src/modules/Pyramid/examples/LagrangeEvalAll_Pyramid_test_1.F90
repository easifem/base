!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Lagrange polynomials of a Pyramid are zeros, not implemented
!
! An error message goes to stderr in each test.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeEvalAll_Pyramid_
USE PyramidInterpolationUtility, ONLY: LagrangeGradientEvalAll_Pyramid
USE PyramidInterpolationUtility, ONLY: LagrangeGradientEvalAll_Pyramid_
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 5), x(3, 2)

xij = RefCoord_Pyramid("BIUNIT")
x = 0.25_DFP

! Test 1: one point
BLOCK
  REAL(DFP) :: ans(5)
  ans = -7.0_DFP
  ans = LagrangeEvalAll_Pyramid(order=1_I4B, x=x(:, 1), xij=xij)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "one point: zeros")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2, 5)
  ans = -7.0_DFP
  ans = LagrangeEvalAll_Pyramid(order=1_I4B, x=x, xij=xij)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "several points: zeros")
END BLOCK

! Test 3: subroutine form, one point
BLOCK
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize
  ans = -7.0_DFP
  tsize = -7
  CALL LagrangeEvalAll_Pyramid_(order=1_I4B, x=x(:, 1), xij=xij, ans=ans, &
                                tsize=tsize)
  CALL OK(tsize .EQ. 0, "one point: tsize is 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "one point: ans is unchanged")
END BLOCK

! Test 4: subroutine form, several points
BLOCK
  REAL(DFP) :: ans(2, 5)
  INTEGER(I4B) :: nrow, ncol
  ans = -7.0_DFP
  nrow = -7
  ncol = -7
  CALL LagrangeEvalAll_Pyramid_(order=1_I4B, x=x, xij=xij, ans=ans, &
                                nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "several points: sizes are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "several points: ans is unchanged")
END BLOCK

! Test 5: gradients
BLOCK
  REAL(DFP) :: ans(2, 5, 3)
  ans = -7.0_DFP
  ans = LagrangeGradientEvalAll_Pyramid(order=1_I4B, x=x, xij=xij)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "gradients: zeros")
END BLOCK

! Test 6: subroutine form, gradients
BLOCK
  REAL(DFP) :: ans(2, 5, 3)
  INTEGER(I4B) :: dims(3)
  ans = -7.0_DFP
  dims = -7
  CALL LagrangeGradientEvalAll_Pyramid_(order=1_I4B, x=x, xij=xij, &
                                        ans=ans, dim1=dims(1), &
                                        dim2=dims(2), dim3=dims(3))
  CALL OK(ALL(dims .EQ. 0), "gradients: sizes are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "gradients: ans is unchanged")
END BLOCK

END PROGRAM main

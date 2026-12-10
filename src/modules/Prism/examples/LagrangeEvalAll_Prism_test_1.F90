!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeEvalAll_Prism returns zeros, it is not implemented
!
! An error message goes to stderr in each test.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism
USE PrismInterpolationUtility, ONLY: LagrangeEvalAll_Prism_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 6), x(3, 2)

xij = RESHAPE(REAL([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                    0, 0, 1, 1, 0, 1, 0, 1, 1], DFP), [3, 6])
x = 0.25_DFP

! Test 1: one point
BLOCK
  REAL(DFP) :: ans(6)
  ans = LagrangeEvalAll_Prism(order=1_I4B, x=x(:, 1), xij=xij)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "one point: zeros")
END BLOCK

! Test 2: several points
BLOCK
  REAL(DFP) :: ans(2, 6)
  ans = LagrangeEvalAll_Prism(order=1_I4B, x=x, xij=xij)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "several points: zeros")
END BLOCK

! Test 3: subroutine form, one point
BLOCK
  REAL(DFP) :: ans(6)
  INTEGER(I4B) :: tsize
  ans = -7.0_DFP
  tsize = -7
  CALL LagrangeEvalAll_Prism_(order=1_I4B, x=x(:, 1), xij=xij, ans=ans, &
                              tsize=tsize)
  CALL OK(tsize .EQ. 0, "one point: tsize is 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "one point: ans is unchanged")
END BLOCK

! Test 4: subroutine form, several points
BLOCK
  REAL(DFP) :: ans(2, 6)
  INTEGER(I4B) :: nrow, ncol
  ans = -7.0_DFP
  nrow = -7
  ncol = -7
  CALL LagrangeEvalAll_Prism_(order=1_I4B, x=x, xij=xij, ans=ans, &
                              nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "several points: sizes are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), "several points: ans is unchanged")
END BLOCK

END PROGRAM main

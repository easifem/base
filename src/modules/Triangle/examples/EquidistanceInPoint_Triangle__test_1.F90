!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing EquidistanceInPoint_Triangle_

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: EquidistanceInPoint_Triangle_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: ans(2, 3)
INTEGER(I4B) :: nrow, ncol

! Test 1: order 2 has no interior point
ans = -1.0_DFP
CALL EquidistanceInPoint_Triangle_(order=2_I4B, ans=ans, nrow=nrow, &
                                   ncol=ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "order 2: no point")
CALL OK(ALL(ans .EQ. -1.0_DFP), "order 2: ans does not change")

! Test 2: order 4 has three interior points
BLOCK
  REAL(DFP) :: expected(2, 3)

  expected(:, 1) = [0.25_DFP, 0.25_DFP]
  expected(:, 2) = [0.50_DFP, 0.25_DFP]
  expected(:, 3) = [0.25_DFP, 0.50_DFP]
  CALL EquidistanceInPoint_Triangle_(order=4_I4B, ans=ans, nrow=nrow, &
                                     ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "order 4: size")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "order 4: points")
END BLOCK

END PROGRAM main

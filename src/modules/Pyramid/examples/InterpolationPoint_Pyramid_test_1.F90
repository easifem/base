!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Interpolation points of a Pyramid
!
! Test 3 writes error messages to stderr.
!
! Changes:
!
! - 2026-12-22: Equidistant points are implemented.
! - 2026-12-23: Test 3 uses `GaussLegendre`; the Lobatto types work.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the function gives the equidistant points
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :), want(:, :)
  LOGICAL :: isok

  ans = InterpolationPoint_Pyramid(order=3_I4B, ipType=Equidistance, &
                                   layout="VEFC")
  want = EquidistancePoint_Pyramid(order=3_I4B)
  isok = ALL(SHAPE(ans) .EQ. [3, 30])
  IF (isok) isok = MAXVAL(ABS(ans - want)) .LT. tol
  CALL OK(isok, "InterpolationPoint_Pyramid: Equidistance")
END BLOCK

! Test 2: the subroutine gives the equidistant points
BLOCK
  REAL(DFP) :: ans(4, 20)
  REAL(DFP), ALLOCATABLE :: want(:, :)
  INTEGER(I4B) :: nrow, ncol

  ans = -7.0_DFP
  CALL InterpolationPoint_Pyramid_(order=2_I4B, ipType=Equidistance, &
                                   ans=ans, nrow=nrow, ncol=ncol, &
                                   layout="VEFC")
  want = EquidistancePoint_Pyramid(order=2_I4B)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 14, &
          "InterpolationPoint_Pyramid_: size")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:14) - want)) .LT. tol, &
          "InterpolationPoint_Pyramid_: Equidistance")
  CALL OK(ALL(ans(4, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, 15:) .EQ. -7.0_DFP), &
          "InterpolationPoint_Pyramid_: the rest of ans is unchanged")
END BLOCK

! Test 3: a point type without the end points has no pyramid points
BLOCK
  REAL(DFP) :: ans(3, 5)
  REAL(DFP), ALLOCATABLE :: res(:, :)
  INTEGER(I4B) :: nrow, ncol
  LOGICAL :: isok

  ans = -7.0_DFP
  CALL InterpolationPoint_Pyramid_(order=1_I4B, &
                                   ipType=GaussLegendre, ans=ans, &
                                   nrow=nrow, ncol=ncol, layout="VEFC")
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "InterpolationPoint_Pyramid_: sizes are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), &
          "InterpolationPoint_Pyramid_: ans is unchanged")

  res = InterpolationPoint_Pyramid(order=1_I4B, &
                                   ipType=GaussLegendre, &
                                   layout="VEFC")
  isok = ALLOCATED(res)
  IF (isok) isok = SIZE(res) .EQ. 0
  CALL OK(isok, "InterpolationPoint_Pyramid: empty array")
END BLOCK

END PROGRAM main

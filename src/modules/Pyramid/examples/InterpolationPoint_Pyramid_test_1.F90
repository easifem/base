!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Interpolation points of a Pyramid that are not implemented
!
! Test 2 writes an error message to stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: EquidistanceInPoint_Pyramid
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: EquidistanceInPoint_Pyramid gives 3 rows and no columns
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  LOGICAL :: isok

  ans = EquidistanceInPoint_Pyramid(order=3_I4B)
  isok = ALLOCATED(ans)
  IF (isok) isok = ALL(SHAPE(ans) .EQ. [3, 0])
  CALL OK(isok, "EquidistanceInPoint_Pyramid: empty array")
END BLOCK

! Test 2: InterpolationPoint_Pyramid_ sets the sizes to 0
BLOCK
  REAL(DFP) :: ans(3, 5)
  INTEGER(I4B) :: nrow, ncol

  ans = -7.0_DFP
  nrow = -7
  ncol = -7
  CALL InterpolationPoint_Pyramid_(order=1_I4B, ipType=Equidistance, &
                                   ans=ans, nrow=nrow, ncol=ncol, &
                                   layout="VEFC")
  CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, &
          "InterpolationPoint_Pyramid_: sizes are 0")
  CALL OK(ALL(ans .EQ. -7.0_DFP), &
          "InterpolationPoint_Pyramid_: ans is unchanged")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing EquidistancePoint_Pyramid and EquidistancePoint_Pyramid_

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid
USE PyramidInterpolationUtility, ONLY: EquidistancePoint_Pyramid_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: xij(3, 5)

! Biunit pyramid vertices
xij(:, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

! Test 1: size of the result
BLOCK
  REAL(DFP) :: ans(3, 14)
  INTEGER(I4B) :: nrow, ncol
  CALL EquidistancePoint_Pyramid_(order=1_I4B, ans=ans, nrow=nrow, &
                                  ncol=ncol, xij=xij)
  CALL OK(nrow == 3 .AND. ncol == 5, &
          "EquidistancePoint_Pyramid_: size for order 1")
  CALL EquidistancePoint_Pyramid_(order=2_I4B, ans=ans, nrow=nrow, &
                                  ncol=ncol, xij=xij)
  CALL OK(nrow == 3 .AND. ncol == 14, &
          "EquidistancePoint_Pyramid_: size for order 2")
END BLOCK

! Test 2: order 1 points are the vertices
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = EquidistancePoint_Pyramid(order=1_I4B, xij=xij)
  CALL OK(SIZE(ans, 1) == 3 .AND. SIZE(ans, 2) == 5, &
          "EquidistancePoint_Pyramid: size for order 1")
  CALL OK(MAXVAL(ABS(ans - xij)) < 1.0E-12_DFP, &
          "EquidistancePoint_Pyramid: order 1 gives vertices")
END BLOCK
END PROGRAM main

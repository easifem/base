!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: InterpolationPoint for prisms and pyramids
!
! Test 3 prints an error to stderr.
!
! Changes:
!
! - 2026-12-22: Pyramids are supported for Equidistance.
! - 2026-12-23: Pyramids are supported for the Lobatto types.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: InterpolationPoint
USE LagrangePolynomialUtility, ONLY: InterpolationPoint_
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns the vertices of the unit prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint(order=1_I4B, elemType=Prism, &
                         ipType=Equidistance, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 6]), "Prism: shape is (3, 6)")
  CALL OK(ALL(ABS(x - RefCoord_Prism("UNIT")) .LT. 1.0E-10_DFP), &
          "Prism: vertices of the unit prism")
END BLOCK

! Test 2: the function returns the vertices of the biunit pyramid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint(order=1_I4B, elemType=Pyramid, &
                         ipType=Equidistance, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 5]), "Pyramid: shape is (3, 5)")
  CALL OK(ALL(ABS(x - RefCoord_Pyramid("BIUNIT")) .LT. 1.0E-10_DFP), &
          "Pyramid: vertices of the biunit pyramid")
END BLOCK

! Test 3: GaussLegendre has no pyramid points; the subroutine sets nrow and
! ncol to 0 and leaves ans alone
BLOCK
  REAL(DFP) :: x(3, 5)
  INTEGER(I4B) :: nrow, ncol
  x = 7.0_DFP
  CALL InterpolationPoint_(order=1_I4B, elemType=Pyramid, &
                           ipType=GaussLegendre, layout="VEFC", &
                           ans=x, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, "Pyramid: nrow=ncol=0")
  CALL OK(ALL(x .EQ. 7.0_DFP), "Pyramid: ans unchanged")
END BLOCK

! Test 4: Lobatto points of a pyramid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :), want(:, :)
  x = InterpolationPoint(order=4_I4B, elemType=Pyramid, &
                         ipType=GaussLegendreLobatto, layout="VEFC")
  want = InterpolationPoint_Pyramid(order=4_I4B, &
                                    ipType=GaussLegendreLobatto, &
                                    layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [3, 55]), "Pyramid, Lobatto: shape is (3, 55)")
  CALL OK(ALL(ABS(x - want) .LT. 1.0E-10_DFP), "Pyramid, Lobatto: points")
END BLOCK

END PROGRAM main

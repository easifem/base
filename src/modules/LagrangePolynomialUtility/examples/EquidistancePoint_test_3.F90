!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: EquidistancePoint for prisms and pyramids
!
! Changes:
!
! - 2026-12-22: Pyramids are supported.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: EquidistancePoint_
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE ReferencePyramid_Method, ONLY: RefCoord_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns the 6 vertices of the unit prism
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint(order=1_I4B, elemType=Prism)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 6]), "Prism: shape is (3, 6)")
  CALL OK(ALL(ABS(x - RefCoord_Prism("UNIT")) .LT. 1.0E-10_DFP), &
          "Prism: vertices of the unit prism")
END BLOCK

! Test 2: the function returns the 5 vertices of the biunit pyramid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint(order=1_I4B, elemType=Pyramid)
  CALL OK(ALL(SHAPE(x) .EQ. [3, 5]), "Pyramid: shape is (3, 5)")
  CALL OK(ALL(ABS(x - RefCoord_Pyramid("BIUNIT")) .LT. 1.0E-10_DFP), &
          "Pyramid: vertices of the biunit pyramid")
END BLOCK

! Test 3: the subroutine gives the 18 nodes of an order 2 prism
BLOCK
  REAL(DFP) :: x(3, 18)
  INTEGER(I4B) :: nrow, ncol
  CALL EquidistancePoint_(order=2_I4B, elemType=Prism, ans=x, &
                          nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 18_I4B, "Prism: nrow=3, ncol=18")
  CALL OK(ALL(ABS(x(:, 7) - [0.5_DFP, 0.0_DFP, 0.0_DFP]) .LT. 1.0E-10_DFP), &
          "Prism: node 7 is the middle of edge 1-2")
END BLOCK

! Test 4: the subroutine gives the 14 nodes of an order 2 pyramid
BLOCK
  REAL(DFP) :: x(3, 15), xij(3, 5)
  INTEGER(I4B) :: nrow, ncol
  x = 7.0_DFP
  xij = 2.0_DFP * RefCoord_Pyramid("BIUNIT")
  CALL EquidistancePoint_(order=2_I4B, elemType=Pyramid, ans=x, &
                          nrow=nrow, ncol=ncol, xij=xij)
  CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 14_I4B, &
          "Pyramid: nrow=3, ncol=14")
  CALL OK(ALL(ABS(x(:, 6) - [0.0_DFP, -2.0_DFP, 0.0_DFP]) .LT. 1.0E-10_DFP), &
          "Pyramid: node 6 is the middle of edge 1-2")
  CALL OK(ALL(ABS(x(:, 14)) .LT. 1.0E-10_DFP), &
          "Pyramid: node 14 is the middle of the base")
  CALL OK(ALL(x(:, 15) .EQ. 7.0_DFP), "Pyramid: the rest is unchanged")
END BLOCK

END PROGRAM main

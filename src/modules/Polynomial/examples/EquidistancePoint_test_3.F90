!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: EquidistancePoint for prisms and pyramids
!
! Prisms are supported. Pyramids are not supported yet; they give an
! empty array and print an error to stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE LagrangePolynomialUtility, ONLY: EquidistancePoint_
USE ReferencePrism_Method, ONLY: RefCoord_Prism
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

! Test 2: the function returns a 0 by 0 array for a pyramid
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = EquidistancePoint(order=1_I4B, elemType=Pyramid)
  CALL OK(ALL(SHAPE(x) .EQ. [0, 0]), "Pyramid: shape is (0, 0)")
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

! Test 4: the subroutine sets nrow and ncol to 0 for a pyramid
BLOCK
  REAL(DFP) :: x(3, 5)
  INTEGER(I4B) :: nrow, ncol
  x = 7.0_DFP
  CALL EquidistancePoint_(order=1_I4B, elemType=Pyramid, ans=x, &
                          nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, "Pyramid: nrow=ncol=0")
  CALL OK(ALL(x .EQ. 7.0_DFP), "Pyramid: ans unchanged")
END BLOCK

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: InterpolationPoint for a point element returns one point,
! the first column of xij

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point
USE LagrangePolynomialUtility, ONLY: InterpolationPoint
USE LagrangePolynomialUtility, ONLY: InterpolationPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the function returns xij(:, 1) when xij has two columns
BLOCK
  REAL(DFP) :: xij(2, 2)
  REAL(DFP), ALLOCATABLE :: x(:, :)
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  xij(:, 2) = [3.0_DFP, 4.0_DFP]
  x = InterpolationPoint(order=0_I4B, elemType=Point, &
                         ipType=Equidistance, xij=xij, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [2, 1]), "function: shape is (2, 1)")
  CALL OK(ALL(x(:, 1) .EQ. xij(:, 1)), "function: x = xij(:, 1)")
END BLOCK

! Test 2: the subroutine sets ncol = 1 and writes only the first column
BLOCK
  REAL(DFP) :: xij(2, 3), x(3, 5)
  INTEGER(I4B) :: nrow, ncol
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  xij(:, 2) = [3.0_DFP, 4.0_DFP]
  xij(:, 3) = [5.0_DFP, 6.0_DFP]
  x = 7.0_DFP
  CALL InterpolationPoint_(order=0_I4B, elemType=Point, &
                           ipType=Equidistance, xij=xij, layout="VEFC", &
                           ans=x, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 1_I4B, &
          "subroutine: nrow=2, ncol=1")
  CALL OK(ALL(x(1:2, 1) .EQ. xij(:, 1)), "subroutine: x(:, 1) = xij(:, 1)")
  CALL OK(ALL(x(:, 2:) .EQ. 7.0_DFP), "subroutine: other columns unchanged")
END BLOCK

! Test 3: without xij the function returns a 0 by 0 array
BLOCK
  REAL(DFP), ALLOCATABLE :: x(:, :)
  x = InterpolationPoint(order=0_I4B, elemType=Point, &
                         ipType=Equidistance, layout="VEFC")
  CALL OK(ALL(SHAPE(x) .EQ. [0, 0]), "no xij: shape is (0, 0)")
END BLOCK

END PROGRAM main

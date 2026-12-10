!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the equidistant points of a triangle for order 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE LagrangePolynomialUtility, ONLY: EquidistancePoint
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: third = 1.0_DFP / 3.0_DFP

! Test 1: the reference triangle
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = EquidistancePoint_Triangle(order=0_I4B)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 1]), "order 0: one point")
  CALL OK(ALL(ABS(ans(:, 1) - third) .LT. tol), "order 0: centroid")
END BLOCK

! Test 2: the generic routine of LagrangePolynomialUtility
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)

  ans = EquidistancePoint(order=0_I4B, elemType=Triangle)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 1]), "generic order 0: one point")
  CALL OK(ALL(ABS(ans(:, 1) - third) .LT. tol), "generic order 0: centroid")
END BLOCK

! Test 3: a triangle in 3D; the routine writes only the first column
BLOCK
  REAL(DFP) :: xij(3, 3), ans(3, 4)
  INTEGER(I4B) :: nrow, ncol

  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  xij(:, 2) = [4.0_DFP, 2.0_DFP, 2.0_DFP]
  xij(:, 3) = [1.0_DFP, 8.0_DFP, 1.0_DFP]
  ans = -100.0_DFP

  CALL EquidistancePoint_Triangle_(order=0_I4B, ans=ans, nrow=nrow, &
                                   ncol=ncol, xij=xij)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 1, "3D order 0: size")
  CALL OK(ALL(ABS(ans(:, 1) - [2.0_DFP, 4.0_DFP, 2.0_DFP]) .LT. tol), &
          "3D order 0: centroid")
  CALL OK(ALL(ABS(ans(:, 2:4) + 100.0_DFP) .LT. tol), &
          "3D order 0: other columns are unchanged")
END BLOCK

END PROGRAM main

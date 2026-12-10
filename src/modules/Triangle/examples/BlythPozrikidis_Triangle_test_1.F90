!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing BlythPozrikidis_Triangle and BlythPozrikidis_Triangle_

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: BlythPozrikidis_Triangle
USE TriangleInterpolationUtility, ONLY: BlythPozrikidis_Triangle_
USE TriangleInterpolationUtility, ONLY: EquidistancePoint_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xij(2, 3)

xij(:, 1) = [1.0_DFP, 1.0_DFP]
xij(:, 2) = [3.0_DFP, 1.0_DFP]
xij(:, 3) = [1.0_DFP, 5.0_DFP]

! Test 1: the nodes of order 2 are the vertices and edge midpoints
BLOCK
  REAL(DFP), ALLOCATABLE :: nodes(:, :), expected(:, :)

  nodes = BlythPozrikidis_Triangle(order=2_I4B, &
                                   ipType=ipopt%GaussLegendreLobatto, &
                                   layout="VEFC", xij=xij)
  expected = EquidistancePoint_Triangle(order=2_I4B, xij=xij)
  CALL OK(ALL(SHAPE(nodes) .EQ. [2, 6]), "order 2: shape")
  CALL OK(MAXVAL(ABS(nodes - expected)) .LT. tol, "order 2: nodes")
END BLOCK

! Test 2: function and subroutine agree
BLOCK
  REAL(DFP), ALLOCATABLE :: nodes(:, :)
  REAL(DFP) :: ans(2, 15)
  INTEGER(I4B) :: nrow, ncol

  nodes = BlythPozrikidis_Triangle(order=4_I4B, &
                                   ipType=ipopt%GaussLegendreLobatto, &
                                   layout="VEFC", xij=xij)
  CALL BlythPozrikidis_Triangle_(order=4_I4B, &
                                 ipType=ipopt%GaussLegendreLobatto, &
                                 ans=ans, nrow=nrow, ncol=ncol, &
                                 layout="VEFC", xij=xij)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 15, "order 4: size")
  CALL OK(MAXVAL(ABS(nodes - ans)) .LT. tol, "order 4: same nodes")
END BLOCK

END PROGRAM main

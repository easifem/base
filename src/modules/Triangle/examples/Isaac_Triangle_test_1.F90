!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing Isaac_Triangle and Isaac_Triangle_

PROGRAM main
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: Isaac_Triangle
USE TriangleInterpolationUtility, ONLY: Isaac_Triangle_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

REAL(DFP), ALLOCATABLE :: nodes(:, :)
REAL(DFP) :: ans(2, 15)
INTEGER(I4B) :: nrow, ncol

nodes = Isaac_Triangle(order=4_I4B, ipType=ipopt%GaussLegendreLobatto, &
                       layout="VEFC")

! Test 1: the nodes are symmetric, so their mean is the centroid
CALL OK(ALL(SHAPE(nodes) .EQ. [2, 15]), "order 4: shape")
CALL OK(MAXVAL(ABS(SUM(nodes, dim=2) - 5.0_DFP)) .LT. tol, &
        "order 4: mean is the centroid")

! Test 2: function and subroutine agree
CALL Isaac_Triangle_(order=4_I4B, ipType=ipopt%GaussLegendreLobatto, &
                     ans=ans, nrow=nrow, ncol=ncol, layout="VEFC")
CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 15, "order 4: size")
CALL OK(MAXVAL(ABS(nodes - ans)) .LT. tol, "order 4: same nodes")

END PROGRAM main

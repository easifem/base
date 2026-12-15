!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeVandermonde gives a column of ones for a point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the function gives one column of ones
BLOCK
  REAL(DFP) :: xij(3, 1)
  REAL(DFP), ALLOCATABLE :: v(:, :)
  xij = 0.5_DFP
  v = LagrangeVandermonde(xij=xij, order=0_I4B, elemType=Point)
  CALL OK(ALL(SHAPE(v) .EQ. [1, 1]), "Point: shape is (1, 1)")
  CALL OK(ALL(ABS(v - 1.0_DFP) .LT. tol), "Point: value is 1")
END BLOCK

! Test 2: the subroutine reports one column and fills ones
BLOCK
  REAL(DFP) :: xij(1, 2), ans(3, 3)
  INTEGER(I4B) :: nrow, ncol
  xij(1, :) = [0.0_DFP, 2.0_DFP]
  ans = -99.0_DFP
  CALL LagrangeVandermonde_(xij=xij, order=0_I4B, elemType=Point, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1, "Point: nrow = 2, ncol = 1")
  CALL OK(ALL(ABS(ans(1:2, 1) - 1.0_DFP) .LT. tol), &
          "Point: column of ones")
END BLOCK

! Test 3: a point with no coordinate rows also works
BLOCK
  REAL(DFP) :: xij(0, 1), ans(1, 1)
  INTEGER(I4B) :: nrow, ncol
  ans = -99.0_DFP
  CALL LagrangeVandermonde_(xij=xij, order=0_I4B, elemType=Point, &
                            ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 1 .AND. ncol .EQ. 1, "Point, no rows: sizes")
  CALL OK(ABS(ans(1, 1) - 1.0_DFP) .LT. tol, "Point, no rows: value 1")
END BLOCK

END PROGRAM main

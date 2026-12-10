!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing RandomPoint for a triangle without a seed

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: RandomPoint
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 5
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(ReferenceTriangle_) :: ref
REAL(DFP) :: xij(2, 3), p(3, n), q(3, n)

! triangle with the vertices (0, 0), (2, 0) and (0, 1)
xij = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, &
               0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 3])
ref = ReferenceTriangle(nsd=2_I4B, domainName="UNIT")

p = RandomPoint(refelem=ref, xij=xij, n=n)

! Test 1: the points are inside the triangle
BLOCK
  CALL OK(ALL(p(1:2, :) .GE. -tol), "x and y are not negative")
  CALL OK(ALL(0.5_DFP * p(1, :) + p(2, :) .LE. 1.0_DFP + tol), &
          "points are below the third edge")
  CALL OK(ALL(ABS(p(3, :)) .LT. tol), "third row is zero")
END BLOCK

! Test 2: the default seed is 1
BLOCK
  q = RandomPoint(refelem=ref, xij=xij, n=n, seed=1_I4B)
  CALL OK(ALL(ABS(p - q) .LT. tol), "default seed is 1")
END BLOCK

END PROGRAM main

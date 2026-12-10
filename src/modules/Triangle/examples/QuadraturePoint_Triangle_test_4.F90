!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the points and weights of QuadraturePoint_Triangle and
! QuadraturePoint_Triangle_ on general triangles in 2D and 3D

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: QuadratureNumber_Triangle
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: triangle in 3D
BLOCK
  REAL(DFP) :: xij(3, 3)

  ! (x2 - x1) x (x3 - x1) = (6, 9, 18), its length is 21: the area is 10.5
  xij(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  xij(:, 2) = [4.0_DFP, 2.0_DFP, 2.0_DFP]
  xij(:, 3) = [1.0_DFP, 8.0_DFP, 0.0_DFP]

  CALL CheckRules(xij, 10.5_DFP, "3D")
END BLOCK

! Test 2: triangle in 2D, where x and y depend on both coordinates
BLOCK
  REAL(DFP) :: xij(2, 3)

  ! the area is (4 * 5 - 2 * 3) / 2 = 7
  xij(:, 1) = [1.0_DFP, 2.0_DFP]
  xij(:, 2) = [5.0_DFP, 4.0_DFP]
  xij(:, 3) = [4.0_DFP, 7.0_DFP]

  CALL CheckRules(xij, 7.0_DFP, "2D")
END BLOCK

CONTAINS

! Checks an economical rule (order 2) and a tensor-product rule (order 22).
SUBROUTINE CheckRules(x, area, label)
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! vertices of the triangle
  REAL(DFP), INTENT(IN) :: area
  !! exact area of the triangle
  CHARACTER(*), INTENT(IN) :: label
  !! name of the case

  REAL(DFP), ALLOCATABLE :: q(:, :), buffer(:, :)
  INTEGER(I4B) :: n, nrow, ncol

  q = QuadraturePoint_Triangle(order=2_I4B, quadType=qpopt%GaussLegendre, &
                               refTriangle="UNIT", xij=x)
  CALL Check(q, x, area, label//" economical")

  n = QuadratureNumber_Triangle(order=22_I4B, quadType=qpopt%GaussLegendre)
  ALLOCATE (buffer(SIZE(x, 1) + 1, n))
  CALL QuadraturePoint_Triangle_(order=22_I4B, &
                                 quadType=qpopt%GaussLegendre, &
                                 refTriangle="UNIT", xij=x, ans=buffer, &
                                 nrow=nrow, ncol=ncol)
  CALL Check(buffer(1:nrow, 1:ncol), x, area, label//" tensor")
END SUBROUTINE CheckRules

! The weights must sum to the area. The integral of the coordinates must be
! the area times the centroid.
SUBROUTINE Check(q, x, area, label)
  REAL(DFP), INTENT(IN) :: q(:, :)
  !! quadrature points and weights
  REAL(DFP), INTENT(IN) :: x(:, :)
  !! vertices of the triangle
  REAL(DFP), INTENT(IN) :: area
  !! exact area of the triangle
  CHARACTER(*), INTENT(IN) :: label
  !! name of the case

  INTEGER(I4B) :: ii, nsd
  REAL(DFP) :: err

  nsd = SIZE(x, 1)
  CALL OK(SIZE(q, 1) .EQ. nsd + 1, label//": number of rows")
  CALL OK(ABS(SUM(q(nsd + 1, :)) - area) .LT. tol, &
          label//": weights sum to the area")

  err = 0.0_DFP
  DO ii = 1, nsd
    err = MAX(err, ABS(SUM(q(nsd + 1, :) * q(ii, :)) &
                       - area * SUM(x(ii, :)) / 3.0_DFP))
  END DO
  CALL OK(err .LT. tol, label//": centroid is exact")
END SUBROUTINE Check

END PROGRAM main

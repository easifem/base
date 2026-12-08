!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Interpolation points of a line for a high order (70).
!
! The matrix form keeps the biunit points in a work array of
! `order + 1` entries, so any order works.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLobatto
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: order = 70

! Test 1: Gauss-Legendre, 71 distinct points inside (-1, 1)
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:, :)
  y = InterpolationPoint_Line(order=order, ipType=GaussLegendre, &
                              layout="V")
  CALL OK(SIZE(y, 1) == 1 .AND. SIZE(y, 2) == order + 1, &
          "GL order 70: 71 points in one row")
  CALL OK(ALL(ABS(y(1, :)) < 1.0_DFP), "GL order 70: points in (-1, 1)")
  CALL OK(ABS(SUM(y(1, :))) < tol, "GL order 70: points are symmetric")
  CALL OK(MinGap(y(1, :)) > 0.0_DFP, "GL order 70: points are distinct")
END BLOCK

! Test 2: Gauss-Legendre-Lobatto, VEFC puts -1 and 1 first
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:, :)
  y = InterpolationPoint_Line(order=order, ipType=GaussLegendreLobatto, &
                              layout="VEFC")
  CALL OK(SIZE(y, 2) == order + 1, "GLL order 70: 71 points")
  CALL OK(ABS(y(1, 1) + 1.0_DFP) < tol .AND. &
          ABS(y(1, 2) - 1.0_DFP) < tol, "GLL order 70: end points first")
  CALL OK(ALL(ABS(y(1, 3:)) < 1.0_DFP), "GLL order 70: interior points")
  CALL OK(ABS(SUM(y(1, :))) < tol, "GLL order 70: points are symmetric")
END BLOCK

CONTAINS

PURE FUNCTION MinGap(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:)
  !! points
  REAL(DFP) :: ans
  !! smallest distance between two points
  INTEGER(I4B) :: ii, jj
  ans = HUGE(1.0_DFP)
  DO ii = 1, SIZE(x) - 1
    DO jj = ii + 1, SIZE(x)
      ans = MIN(ans, ABS(x(ii) - x(jj)))
    END DO
  END DO
END FUNCTION MinGap

END PROGRAM main

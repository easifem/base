!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Testing GetPoints, which returns the coordinates without weights

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetPoints
USE QuadraturePoint_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadraturePoint_) :: obj
INTEGER(I4B) :: txi

! Test 1: points in 1D, 2D and 3D. The object is used again, first with more
! points, and then with fewer points.
DO txi = 1, 3
  CALL Check(txi, 2_I4B)
  CALL Check(txi, 5_I4B)
  CALL Check(txi, 1_I4B)
END DO

! Test 2: a result that goes directly to another routine
CALL Initiate(obj=obj, points=Array(2_I4B, 4_I4B))
CALL OK(Total(GetPoints(obj)) .EQ. SUM(Array(2_I4B, 4_I4B)) &
        - SUM(Weights(2_I4B, 4_I4B)), "GetPoints1: as an argument")

CONTAINS

SUBROUTINE Check(txi, n)
  INTEGER(I4B), INTENT(IN) :: txi, n
  REAL(DFP) :: pts(txi + 1, n)
  INTEGER(I4B) :: ii

  pts = Array(txi, n)
  CALL Initiate(obj=obj, points=pts)

  CALL OK(ALL(SHAPE(GetPoints(obj)) .EQ. [txi, n]), "GetPoints1: shape")
  CALL OK(ALL(GetPoints(obj) .EQ. pts(1:txi, :)), "GetPoints1: values")
  DO ii = 1, txi
    CALL OK(SIZE(GetPoints(obj, dim=ii)) .EQ. n, "GetPoints2: size")
    CALL OK(ALL(GetPoints(obj, dim=ii) .EQ. pts(ii, :)), &
            "GetPoints2: values")
  END DO
END SUBROUTINE Check

! coordinates and weights, all entries are different
PURE FUNCTION Array(txi, n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: txi, n
  REAL(DFP) :: ans(txi + 1, n)
  INTEGER(I4B) :: ii, jj

  DO CONCURRENT(ii=1:txi + 1, jj=1:n)
    ans(ii, jj) = REAL(10 * jj + ii, DFP)
  END DO
END FUNCTION Array

PURE FUNCTION Weights(txi, n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: txi, n
  REAL(DFP) :: ans(n), temp(txi + 1, n)

  temp = Array(txi, n)
  ans = temp(txi + 1, :)
END FUNCTION Weights

PURE FUNCTION Total(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :)
  REAL(DFP) :: ans

  ans = SUM(x)
END FUNCTION Total

END PROGRAM main

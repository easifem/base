!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: TensorQuadraturePoint_Triangle is exact for even and odd orders
!
! The integral of x^a y^b over the unit triangle is a! b! / (a + b + 2)!.
! The rule of order p must be exact when a + b <= p. Odd orders had too few
! points in y (easifem/base#1154).

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle
USE TriangleInterpolationUtility, ONLY: TensorQuadraturePoint_Triangle
USE TriangleInterpolationUtility, ONLY: TensorQuadraturePoint_Triangle_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: gl = qpopt%GaussLegendre
REAL(DFP), ALLOCATABLE :: q(:, :)
REAL(DFP) :: buffer(3, 100)
INTEGER(I4B) :: ord, nrow, ncol
CHARACTER(16) :: astr

! Test 1: orders 0 to 9, function and subroutine
DO ord = 0, 9
  WRITE (astr, "(A, I0)") "order ", ord
  q = TensorQuadraturePoint_Triangle(order=ord, quadType=gl, &
                                     refTriangle="UNIT")
  CALL OK(MaxError(q, ord) .LT. tol, TRIM(astr)//": function is exact")

  CALL TensorQuadraturePoint_Triangle_(order=ord, quadType=gl, &
                                       refTriangle="UNIT", ans=buffer, &
                                       nrow=nrow, ncol=ncol)
  CALL OK(MaxError(buffer(1:nrow, 1:ncol), ord) .LT. tol, &
          TRIM(astr)//": subroutine is exact")
END DO

! Test 2: QuadraturePoint_Triangle uses the tensor rule above order 20.
! The error of y^21 was 1.0E-13, so check the relative error.
DO ord = 21, 23
  WRITE (astr, "(A, I0)") "order ", ord
  q = QuadraturePoint_Triangle(order=ord, quadType=gl, refTriangle="UNIT")
  CALL OK(ABS(SUM(q(2, :)**ord * q(3, :)) * (ord + 1) * (ord + 2) &
              - 1.0_DFP) .LT. tol, TRIM(astr)//": y^order is exact")
END DO

CONTAINS

! Largest error of the rule over the monomials up to the given order
PURE FUNCTION MaxError(rule, order) RESULT(ans)
  REAL(DFP), INTENT(IN) :: rule(:, :)
  !! points in rows 1 and 2, weights in row 3
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the rule
  REAL(DFP) :: ans
  !! largest absolute error
  INTEGER(I4B) :: a, b
  REAL(DFP) :: exact

  ans = 0.0_DFP
  DO b = 0, order
    DO a = 0, order - b
      exact = GAMMA(REAL(a + 1, DFP)) * GAMMA(REAL(b + 1, DFP)) &
              / GAMMA(REAL(a + b + 3, DFP))
      ans = MAX(ans, ABS(SUM(rule(1, :)**a * rule(2, :)**b * rule(3, :)) &
                         - exact))
    END DO
  END DO
END FUNCTION MaxError

END PROGRAM main

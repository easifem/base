!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: QuadraturePoint_Triangle is exact for every order from 0 to 22
!
! The integral of x^a y^b over the unit triangle is
! a! b! / (a + b + 2)!. The rule of order p must be
! exact when a + b <= p. Up to order 20 the points and weights come
! from tables, and some entries were mistyped (easifem/base#1161).

PROGRAM main
USE BaseType, ONLY: qpopt => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: QuadraturePoint_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 2.0E-12_DFP
INTEGER(I4B), PARAMETER :: maxOrder = 22
REAL(DFP), ALLOCATABLE :: q(:, :)
REAL(DFP) :: exact, approx, maxErr
INTEGER(I4B) :: order, a, b
CHARACTER(48) :: astr

DO order = 0, maxOrder
  q = QuadraturePoint_Triangle(order=order, quadType=qpopt%GaussLegendre, &
                               refTriangle="UNIT")

  maxErr = 0.0_DFP
  DO b = 0, order
    DO a = 0, order - b
      exact = GAMMA(REAL(a + 1, DFP)) * GAMMA(REAL(b + 1, DFP)) &
              / GAMMA(REAL(a + b + 3, DFP))
      approx = SUM(q(1, :)**a * q(2, :)**b * q(3, :))
      maxErr = MAX(maxErr, ABS(approx - exact))
    END DO
  END DO

  WRITE (astr, "(A, I0, A, ES8.1)") "order ", order, ": exact, error ", maxErr
  CALL OK(maxErr .LT. tol, TRIM(astr))
END DO

END PROGRAM main

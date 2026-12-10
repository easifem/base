!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the degree of exactness of the tensor rule

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendreQP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: QuadraturePoint_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: &
  TensorQuadraturePoint_Tetrahedron
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CHARACTER(2) :: str
INTEGER(I4B) :: order

! Test 1: the rule integrates every monomial up to degree order exactly,
! for even and odd orders
DO order = 1, 8
  WRITE (str, "(I0)") order
  CALL OK(MaxError(TensorQuadraturePoint_Tetrahedron(order=order, &
            quadType=GaussLegendreQP, refTetrahedron="UNIT"), order) &
          .LT. tol, "exact for order "//TRIM(str))
END DO

! Test 2: QuadraturePoint_Tetrahedron uses the tensor rule above order 21
CALL OK(MaxError(QuadraturePoint_Tetrahedron(order=23_I4B, &
          quadType=GaussLegendreQP, refTetrahedron="UNIT"), 23_I4B) &
        .LT. tol, "QuadraturePoint_Tetrahedron, order 23")

CONTAINS

! Largest error of the rule q over the monomials x^a y^b z^c with
! a + b + c <= order. On the unit tetrahedron,
! int x^a y^b z^c = a! b! c! / (a + b + c + 3)!
FUNCTION MaxError(q, order) RESULT(ans)
  REAL(DFP), INTENT(IN) :: q(:, :)
  !! quadrature points and weights
  INTEGER(I4B), INTENT(IN) :: order
  !! highest degree
  REAL(DFP) :: ans
  !! largest error

  REAL(DFP) :: exact, val
  INTEGER(I4B) :: a, b, c

  ans = 0.0_DFP
  DO a = 0, order
    DO b = 0, order - a
      DO c = 0, order - a - b
        exact = Fact(a) * Fact(b) * Fact(c) / Fact(a + b + c + 3)
        val = SUM(q(4, :) * q(1, :)**a * q(2, :)**b * q(3, :)**c)
        ans = MAX(ans, ABS(val - exact))
      END DO
    END DO
  END DO
END FUNCTION MaxError

PURE FUNCTION Fact(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! a number, 0 or more
  REAL(DFP) :: ans
  !! n!
  ans = GAMMA(REAL(n + 1, DFP))
END FUNCTION Fact

END PROGRAM main

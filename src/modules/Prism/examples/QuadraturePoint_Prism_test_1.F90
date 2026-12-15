!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing QuadraturePoint_Prism and TensorQuadraturePoint_Prism
!
! On the unit prism,
! the integral of x^a y^b z^c is a! b! / (a + b + 2)! / (c + 1).
! A rule of order p integrates it exactly when a + b <= p and c <= p.
! The test with a wrong number of points prints an error to stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: QuadraturePoint_Prism
USE PrismInterpolationUtility, ONLY: TensorQuadraturePoint_Prism
USE ReferencePrism_Method, ONLY: RefCoord_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), ALLOCATABLE :: x(:, :)
INTEGER(I4B) :: ord

! Test 1: QuadraturePoint_Prism from the order is exact
DO ord = 1, 6
  x = QuadraturePoint_Prism(order=ord, quadType=GaussLegendre, &
                            refPrism="UNIT")
  CALL CheckExact(ord, "points from order")
END DO

! Test 2: TensorQuadraturePoint_Prism from the order is exact
DO ord = 1, 6
  x = TensorQuadraturePoint_Prism(order=ord, quadType=GaussLegendre, &
                                  refPrism="UNIT")
  CALL CheckExact(ord, "tensor points from order")
END DO

! Test 3: TensorQuadraturePoint_Prism from the number of points
! Three Gauss-Lobatto points in x are exact to degree 3.
BLOCK
  INTEGER(I4B), PARAMETER :: n(1) = [3_I4B]
  x = TensorQuadraturePoint_Prism(nipsx=n, nipsy=n, nipsz=n, &
                                  quadType=GaussLegendre, refPrism="UNIT")
  CALL OK(ALL(SHAPE(x) .EQ. [4, 27]), "tensor points from nips: shape")
  CALL CheckExact(3_I4B, "tensor points from nips")
END BLOCK

! Test 4: QuadraturePoint_Prism from the number of points
BLOCK
  REAL(DFP), ALLOCATABLE :: y(:, :)
  INTEGER(I4B) :: nips(1)
  y = QuadraturePoint_Prism(order=4_I4B, quadType=GaussLegendre, &
                            refPrism="UNIT")
  nips(1) = SIZE(y, 2)
  x = QuadraturePoint_Prism(nips=nips, quadType=GaussLegendre, &
                            refPrism="UNIT")
  CALL OK(ALL(SHAPE(x) .EQ. SHAPE(y)), "points from nips: shape")
  CALL CheckExact(4_I4B, "points from nips")

  nips(1) = 7
  x = QuadraturePoint_Prism(nips=nips, quadType=GaussLegendre, &
                            refPrism="UNIT")
  CALL OK(ALL(SHAPE(x) .EQ. [4, 0]), "no rule with 7 points: shape (4, 0)")
END BLOCK

! Test 5: biunit prism, the volume is 4
BLOCK
  x = QuadraturePoint_Prism(order=2_I4B, quadType=GaussLegendre, &
                            refPrism="BIUNIT")
  CALL OK(ABS(SUM(x(4, :)) - 4.0_DFP) .LT. tol, "biunit prism: volume")
  CALL OK(ALL(x(1:3, :) .GT. -1.0_DFP) .AND. ALL(x(1:3, :) .LT. 1.0_DFP), &
          "biunit prism: points inside")
END BLOCK

! Test 6: a general prism given by xij
BLOCK
  REAL(DFP) :: xij(3, 6)
  ! unit prism scaled by 2 in x and sheared: top face moved by (1, 0)
  xij = RefCoord_Prism("UNIT")
  xij(1, :) = 2.0_DFP * xij(1, :) + xij(3, :)
  x = QuadraturePoint_Prism(order=2_I4B, quadType=GaussLegendre, &
                            refPrism="UNIT", xij=xij)
  CALL OK(ABS(SUM(x(4, :)) - 1.0_DFP) .LT. tol, "general prism: volume")
END BLOCK

CONTAINS

! Checks the rule in x on all monomials of the given order
SUBROUTINE CheckExact(order, label)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the rule
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check

  INTEGER(I4B) :: a, b, c
  REAL(DFP) :: exact, approx, maxErr
  CHARACTER(16) :: astr

  maxErr = 0.0_DFP
  DO c = 0, order
    DO b = 0, order
      DO a = 0, order - b
        exact = Factorial(a) * Factorial(b) / Factorial(a + b + 2) &
                / REAL(c + 1, DFP)
        approx = SUM(x(1, :)**a * x(2, :)**b * x(3, :)**c * x(4, :))
        maxErr = MAX(maxErr, ABS(approx - exact))
      END DO
    END DO
  END DO

  WRITE (astr, "(A, I0)") ", order ", order
  CALL OK(maxErr .LT. tol, label//TRIM(astr)//": exact")
END SUBROUTINE CheckExact

! Factorial of n as a real number
PURE FUNCTION Factorial(n) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! a non-negative integer
  REAL(DFP) :: ans
  !! n!
  INTEGER(I4B) :: ii
  ans = 1.0_DFP
  DO ii = 2, n
    ans = ans * ii
  END DO
END FUNCTION Factorial

END PROGRAM main

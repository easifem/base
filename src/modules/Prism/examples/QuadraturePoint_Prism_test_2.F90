!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing QuadraturePoint_Prism_ and QuadratureNumber_Prism
!
! On the unit prism,
! the integral of x^a y^b z^c is a! b! / (a + b + 2)! / (c + 1).
! Test 4 uses numbers of points without a rule and prints two errors to
! stderr.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLegendre
USE GlobalData, ONLY: GaussLegendreLobatto
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: QuadratureNumber_Prism
USE PrismInterpolationUtility, ONLY: QuadraturePoint_Prism
USE PrismInterpolationUtility, ONLY: QuadraturePoint_Prism_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
!! the stored triangle rule of order 4 is accurate to 1.5E-11 only
INTEGER(I4B), PARAMETER :: gl = GaussLegendre
INTEGER(I4B), PARAMETER :: gll = GaussLegendreLobatto
REAL(DFP) :: x(5, 200)
REAL(DFP), ALLOCATABLE :: y(:, :)
INTEGER(I4B) :: nrow, ncol

! Test 1: the subroutine from the order gives the rule of the function
y = QuadraturePoint_Prism(order=3_I4B, quadType=gl, refPrism="BIUNIT")
CALL QuadraturePoint_Prism_(order=3_I4B, quadType=gl, refPrism="BIUNIT", &
                            ans=x, nrow=nrow, ncol=ncol)
CALL OK(ALL([nrow, ncol] .EQ. SHAPE(y)), "order: size")
CALL OK(MAXVAL(ABS(x(1:nrow, 1:ncol) - y)) .LT. tol, "order: same rule")

! Test 2: the same with the total number of points
CALL QuadraturePoint_Prism_(nips=[ncol], quadType=gl, refPrism="BIUNIT", &
                            ans=x, nrow=nrow, ncol=ncol)
CALL OK(ALL([nrow, ncol] .EQ. SHAPE(y)), "nips: size")
CALL OK(MAXVAL(ABS(x(1:nrow, 1:ncol) - y)) .LT. tol, "nips: same rule")

! Test 3: order 4 in (x, y) and order 1 in z, then the reverse
CALL CheckOrders(orderxy=4_I4B, orderz=1_I4B)
CALL CheckOrders(orderxy=1_I4B, orderz=5_I4B)

! Test 4: 3 points in the triangle and 4 Lobatto points in z
CALL QuadraturePoint_Prism_(nipsxy=[3_I4B], nipsz=[4_I4B], quadType1=gl, &
                            quadType2=gll, refPrism="UNIT", ans=x, &
                            nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 12, "nipsxy, nipsz: size")
CALL OK(MAXVAL(ABS(x(3, 1:3))) .LT. tol .AND. &
        MAXVAL(ABS(x(3, 10:12) - 1.0_DFP)) .LT. tol, &
        "nipsxy, nipsz: Lobatto points on both triangles")
CALL OK(MaxError(2_I4B, 5_I4B) .LT. tol, "nipsxy, nipsz: exact")

CALL QuadraturePoint_Prism_(nipsxy=[5_I4B], nipsz=[4_I4B], quadType1=gl, &
                            quadType2=gl, refPrism="UNIT", ans=x, &
                            nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "no triangle rule with 5 points")

CALL QuadraturePoint_Prism_(nips=[7_I4B], quadType=gl, refPrism="UNIT", &
                            ans=x, nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "no prism rule with 7 points")

CONTAINS

! Checks size and exactness of the rule with two orders
SUBROUTINE CheckOrders(orderxy, orderz)
  INTEGER(I4B), INTENT(IN) :: orderxy
  !! order in (x, y)
  INTEGER(I4B), INTENT(IN) :: orderz
  !! order in z
  INTEGER(I4B) :: tnips

  tnips = QuadratureNumber_Prism(orderxy=orderxy, orderz=orderz, &
                                 quadType1=gl, quadType2=gl)
  CALL QuadraturePoint_Prism_(orderxy=orderxy, orderz=orderz, &
                              quadType1=gl, quadType2=gl, &
                              refPrism="UNIT", ans=x, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. tnips, "two orders: size")
  CALL OK(MaxError(orderxy, orderz) .LT. tol, "two orders: exact")
END SUBROUTINE CheckOrders

! Largest error of the rule in x over the monomials of the given orders
FUNCTION MaxError(orderxy, orderz) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: orderxy
  !! order in (x, y)
  INTEGER(I4B), INTENT(IN) :: orderz
  !! order in z
  REAL(DFP) :: ans
  !! largest absolute error
  INTEGER(I4B) :: a, b, c
  REAL(DFP) :: exact, approx

  ans = 0.0_DFP
  DO c = 0, orderz
    DO b = 0, orderxy
      DO a = 0, orderxy - b
        exact = GAMMA(REAL(a + 1, DFP)) * GAMMA(REAL(b + 1, DFP)) &
                / GAMMA(REAL(a + b + 3, DFP)) / REAL(c + 1, DFP)
        approx = SUM(x(1, 1:ncol)**a * x(2, 1:ncol)**b &
                     * x(3, 1:ncol)**c * x(4, 1:ncol))
        ans = MAX(ans, ABS(approx - exact))
      END DO
    END DO
  END DO
END FUNCTION MaxError

END PROGRAM main

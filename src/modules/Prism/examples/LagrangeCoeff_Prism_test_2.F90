!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeCoeff_Prism with given interpolation points

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: LagrangeCoeff_Prism
USE PrismInterpolationUtility, ONLY: LagrangeDegree_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: order 1, polynomial 1 is (1 - x - y) * (1 - z).
! The monomials are 1, x, y, z, xz, yz.
BLOCK
  REAL(DFP) :: xij(3, 6), ans(6), expected(6)
  xij = RESHAPE(REAL([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                      0, 0, 1, 1, 0, 1, 0, 1, 1], DFP), [3, 6])
  expected = REAL([1, -1, -1, -1, 1, 1], DFP)
  ans = LagrangeCoeff_Prism(order=1_I4B, i=1_I4B, xij=xij)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "order 1: polynomial 1")
END BLOCK

! Test 2: order 2, polynomial j is 1 at node j and 0 at other nodes
BLOCK
  INTEGER(I4B), PARAMETER :: order = 2, n = 18
  REAL(DFP) :: xij(3, n), tri(2, 6), v(n, n), eye(n, n), coeff(n, n), c(n)
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  INTEGER(I4B) :: ii, jj

  tri = RESHAPE(0.5_DFP * REAL([0, 0, 2, 0, 0, 2, 1, 0, 1, 1, 0, 1], DFP), &
                [2, 6])
  DO jj = 0, 2
    xij(1:2, 6 * jj + 1:6 * jj + 6) = tri
    xij(3, 6 * jj + 1:6 * jj + 6) = REAL(jj - 1, DFP)
  END DO

  degree = LagrangeDegree_Prism(order=order)
  eye = 0.0_DFP
  DO jj = 1, n
    eye(jj, jj) = 1.0_DFP
    DO ii = 1, n
      v(ii, jj) = PRODUCT(xij(:, ii)**degree(jj, :))
    END DO
  END DO

  coeff = LagrangeCoeff_Prism(order=order, xij=xij)
  CALL OK(ALL(ABS(MATMUL(v, coeff) - eye) .LT. tol), &
          "order 2: all polynomials")

  c = LagrangeCoeff_Prism(order=order, i=5_I4B, xij=xij)
  CALL OK(ALL(ABS(c - coeff(:, 5)) .LT. tol), &
          "order 2: polynomial 5 is column 5")
END BLOCK

END PROGRAM main

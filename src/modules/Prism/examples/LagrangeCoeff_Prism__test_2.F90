!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeCoeff_Prism_ with given interpolation points
!
! The coefficients go into caller arrays larger than needed.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PrismInterpolationUtility, ONLY: LagrangeCoeff_Prism_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 6), expected(6)

! Polynomial 1 is (1 - x - y) * (1 - z).
! The monomials are 1, x, y, z, xz, yz.
xij = RESHAPE(REAL([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                    0, 0, 1, 1, 0, 1, 0, 1, 1], DFP), [3, 6])
expected = REAL([1, -1, -1, -1, 1, 1], DFP)

! Test 1: coefficients of one polynomial
BLOCK
  REAL(DFP) :: ans(8)
  INTEGER(I4B) :: tsize
  ans = -7.0_DFP
  CALL LagrangeCoeff_Prism_(order=1_I4B, i=1_I4B, xij=xij, ans=ans, &
                            tsize=tsize)
  CALL OK(tsize .EQ. 6, "tsize is 6")
  CALL OK(ALL(ABS(ans(1:6) - expected) .LT. tol), "polynomial 1")
  CALL OK(ALL(ans(7:8) .EQ. -7.0_DFP), "entries after tsize untouched")
END BLOCK

! Test 2: coefficients of all polynomials
BLOCK
  REAL(DFP) :: ans(8, 8)
  INTEGER(I4B) :: nrow, ncol
  ans = -7.0_DFP
  CALL LagrangeCoeff_Prism_(order=1_I4B, xij=xij, ans=ans, nrow=nrow, &
                            ncol=ncol)
  CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 6, "nrow and ncol are 6")
  CALL OK(ALL(ABS(ans(1:6, 1) - expected) .LT. tol), &
          "column 1 is polynomial 1")
  CALL OK(ALL(ABS(SUM(ans(1:6, 1:6), DIM=2) - &
                  REAL([1, 0, 0, 0, 0, 0], DFP)) .LT. tol), &
          "the polynomials sum to 1")
  CALL OK(ALL(ans(7:8, :) .EQ. -7.0_DFP) .AND. &
          ALL(ans(:, 7:8) .EQ. -7.0_DFP), "other entries untouched")
END BLOCK

END PROGRAM main

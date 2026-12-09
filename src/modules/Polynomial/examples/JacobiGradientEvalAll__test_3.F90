!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiGradientEvalAll_ for alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: filler = -99.0_DFP
REAL(DFP), PARAMETER :: alpha = -0.5_DFP
REAL(DFP), PARAMETER :: beta = -0.5_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP

! P_n^(-1/2,-1/2) = c_n T_n, so the derivatives of degree 0 to 3 are
! 0, 0.5, 1.5 x and 3.75 x^2 - 0.9375

! Test 1: scalar x, n = 3, storage larger than n + 1
BLOCK
  REAL(DFP) :: ans(6), expected(4)
  INTEGER(I4B) :: tsize
  ans = filler
  CALL JacobiGradientEvalAll_(n=3_I4B, alpha=alpha, beta=beta, x=x0, &
                              ans=ans, tsize=tsize)
  expected = [0.0_DFP, 0.5_DFP, 1.5_DFP * x0, &
              3.75_DFP * x0 * x0 - 0.9375_DFP]
  CALL OK(tsize .EQ. 4, "Scalar x, tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(1:4) - expected)) .LT. tol, &
          "Scalar x, alpha=beta=-0.5, n=3")
  CALL OK(ALL(ans(5:6) .EQ. filler), &
          "Scalar x, entries after tsize are not changed")
END BLOCK

! Test 2: vector x, n = 3, storage larger than needed
BLOCK
  REAL(DFP) :: ans(4, 6), x(3)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = filler
  CALL JacobiGradientEvalAll_(n=3_I4B, alpha=alpha, beta=beta, x=x, &
                              ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "Vector x, nrow and ncol")
  CALL OK(ALL(ans(4, :) .EQ. filler) .AND. &
          ALL(ans(:, 5:6) .EQ. filler), &
          "Vector x, entries outside the result are not changed")
  CALL OK(MAXVAL(ABS(ans(1:3, 1))) .LT. tol .AND. &
          MAXVAL(ABS(ans(1:3, 2) - 0.5_DFP)) .LT. tol, &
          "Vector x, columns of degree 0 and 1")
  CALL OK(MAXVAL(ABS(ans(1:3, 3) - 1.5_DFP * x)) .LT. tol, &
          "Vector x, column of degree 2")
  CALL OK(MAXVAL(ABS(ans(1:3, 4) - (3.75_DFP * x * x - 0.9375_DFP))) &
          .LT. tol, "Vector x, column of degree 3")
END BLOCK

END PROGRAM main

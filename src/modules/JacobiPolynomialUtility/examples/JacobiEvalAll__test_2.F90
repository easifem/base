!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiEvalAll_ at one point and with larger storage

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: filler = -99.0_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP

! Test 1: scalar x, storage larger than n + 1
BLOCK
  REAL(DFP) :: ans(5), expected(3)
  INTEGER(I4B) :: tsize
  ans = filler
  CALL JacobiEvalAll_(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x0, &
                      ans=ans, tsize=tsize)
  expected = [1.0_DFP, 1.5_DFP * x0 + 0.5_DFP, &
              2.5_DFP * x0 * x0 + x0 - 0.5_DFP]
  CALL OK(tsize .EQ. 3, "Scalar x, tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(1:3) - expected)) .LT. tol, &
          "Scalar x, alpha=1, beta=0")
  CALL OK(ALL(ans(4:5) .EQ. filler), &
          "Scalar x, entries after tsize are not changed")
END BLOCK

! Test 2: scalar x, n = 0 and n < 0
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize
  ans = filler
  CALL JacobiEvalAll_(n=0_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x0, &
                      ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1, "Scalar x, n=0, tsize is 1")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "Scalar x, n=0")
  CALL JacobiEvalAll_(n=-1_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x0, &
                      ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "Scalar x, n=-1, tsize is 0")
END BLOCK

! Test 3: vector x, alpha = 1, beta = 0, storage larger than needed
BLOCK
  REAL(DFP) :: ans(4, 5), x(3)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = filler
  CALL JacobiEvalAll_(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x, &
                      ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "Vector x, nrow and ncol")
  CALL OK(ALL(ans(4, :) .EQ. filler) .AND. &
          ALL(ans(:, 4:5) .EQ. filler), &
          "Vector x, entries outside the result are not changed")
  CALL OK(MAXVAL(ABS(ans(1:3, 2) - (1.5_DFP * x + 0.5_DFP))) .LT. tol, &
          "Vector x, alpha=1, beta=0, column of degree 1")
  CALL OK(MAXVAL(ABS(ans(1:3, 3) - (2.5_DFP * x * x + x - 0.5_DFP))) &
          .LT. tol, "Vector x, alpha=1, beta=0, column of degree 2")
END BLOCK

END PROGRAM main

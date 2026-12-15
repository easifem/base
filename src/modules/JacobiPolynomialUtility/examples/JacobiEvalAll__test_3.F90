!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: JacobiEvalAll_ with vector x agrees with the scalar version

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = 2.0_DFP
REAL(DFP), PARAMETER :: beta = 0.5_DFP
INTEGER(I4B), PARAMETER :: n = 4_I4B
INTEGER(I4B), PARAMETER :: npts = 5_I4B

! Test 1: degree 1 column is (1 + (alpha+beta)/2) x + (alpha-beta)/2
BLOCK
  REAL(DFP) :: ans(npts, n + 1), x(npts), expected(npts)
  INTEGER(I4B) :: nrow, ncol
  x = [-1.0_DFP, -0.4_DFP, 0.0_DFP, 0.3_DFP, 1.0_DFP]
  CALL JacobiEvalAll_(n=n, alpha=alpha, beta=beta, x=x, ans=ans, &
                      nrow=nrow, ncol=ncol)
  expected = (1.0_DFP + 0.5_DFP * (alpha + beta)) * x &
             + 0.5_DFP * (alpha - beta)
  CALL OK(nrow .EQ. npts .AND. ncol .EQ. n + 1, "nrow and ncol")
  CALL OK(MAXVAL(ABS(ans(:, 2) - expected)) .LT. tol, &
          "Vector x, alpha=2, beta=0.5, column of degree 1")
END BLOCK

! Test 2: every row equals the scalar result at that point
BLOCK
  REAL(DFP) :: ans(npts, n + 1), x(npts), ans0(n + 1), err
  INTEGER(I4B) :: nrow, ncol, tsize, ii
  x = [-1.0_DFP, -0.4_DFP, 0.0_DFP, 0.3_DFP, 1.0_DFP]
  CALL JacobiEvalAll_(n=n, alpha=alpha, beta=beta, x=x, ans=ans, &
                      nrow=nrow, ncol=ncol)
  err = 0.0_DFP
  DO ii = 1, npts
    CALL JacobiEvalAll_(n=n, alpha=alpha, beta=beta, x=x(ii), &
                        ans=ans0, tsize=tsize)
    err = MAX(err, MAXVAL(ABS(ans(ii, :) - ans0)))
  END DO
  CALL OK(err .LT. tol, "Vector x matches scalar x for all degrees")
END BLOCK

END PROGRAM main

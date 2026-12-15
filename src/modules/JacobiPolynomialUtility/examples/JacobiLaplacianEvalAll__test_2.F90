!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiLaplacianEvalAll_ up to degree 2

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiLaplacianEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: filler = -99.0_DFP

! Test 1: scalar x
BLOCK
  REAL(DFP) :: ans(4)
  INTEGER(I4B) :: tsize
  ans = filler
  tsize = -1
  CALL JacobiLaplacianEvalAll_(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                               x=0.3_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "Scalar x, tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(1:3) - [0.0_DFP, 0.0_DFP, 5.0_DFP])) &
          .LT. tol, "Scalar x, n=2, alpha=1, beta=0")
  CALL OK(ans(4) .EQ. filler, &
          "Scalar x, entries after tsize are not changed")
END BLOCK

! Test 2: vector x, storage larger than needed
BLOCK
  REAL(DFP) :: ans(4, 4), x(3)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = filler
  nrow = -1
  ncol = -1
  CALL JacobiLaplacianEvalAll_(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                               x=x, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "Vector x, nrow and ncol")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:2))) .LT. tol, &
          "Vector x, columns of degree 0 and 1")
  CALL OK(MAXVAL(ABS(ans(1:3, 3) - 5.0_DFP)) .LT. tol, &
          "Vector x, column of degree 2")
  CALL OK(ALL(ans(4, :) .EQ. filler) .AND. &
          ALL(ans(:, 4) .EQ. filler), &
          "Vector x, entries outside the result are not changed")
END BLOCK

END PROGRAM main

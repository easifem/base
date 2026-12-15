!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1LaplacianEvalAll_ against analytic second derivatives

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1LaplacianEvalAll_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP

! Test 1: scalar x
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize
  ans = mark
  tsize = -1
  CALL Chebyshev1LaplacianEvalAll_(n=3_I4B, x=x, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(ABS(ans(4) - 24.0_DFP * x) .LT. tol, "degree 3, scalar x")
  CALL OK(ans(5) .EQ. mark, "unused entry is untouched")
END BLOCK

! Test 2: vector x, points in rows
BLOCK
  REAL(DFP) :: x(3), ans(3, 5)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.1_DFP, 0.3_DFP]
  ans = mark
  nrow = -1
  ncol = -1
  CALL Chebyshev1LaplacianEvalAll_(n=4_I4B, x=x, ans=ans, nrow=nrow, &
                                   ncol=ncol)
  CALL OK(nrow .EQ. 3, "nrow is the number of points")
  CALL OK(ncol .EQ. 5, "ncol is n+1")
  CALL OK(MAXVAL(ABS(ans(:, 5) - (96.0_DFP * x**2 - 16.0_DFP))) &
          .LT. tol, "degree 4, vector x")
END BLOCK
END PROGRAM main

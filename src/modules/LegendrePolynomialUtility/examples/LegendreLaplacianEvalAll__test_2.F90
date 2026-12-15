!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LegendreLaplacianEvalAll_ sizes and values

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreLaplacianEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP

! Test 1: one point, ans larger than needed
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize
  ans = mark
  tsize = -1
  CALL LegendreLaplacianEvalAll_(n=3_I4B, x=x, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(1:4) - [0.0_DFP, 0.0_DFP, 3.0_DFP, &
                                 15.0_DFP * x])) .LT. tol, "scalar x")
  CALL OK(ans(5) .EQ. mark, "unused entry is not changed")
END BLOCK

! Test 2: many points, ans larger than needed
BLOCK
  REAL(DFP) :: x(3), ans(4, 5)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = mark
  nrow = -1
  ncol = -1
  CALL LegendreLaplacianEvalAll_(n=3_I4B, x=x, ans=ans, nrow=nrow, &
                                 ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "nrow and ncol")
  CALL OK(MAXVAL(ABS(ans(1:3, 1:2))) .LT. tol, "degrees 0 and 1 vanish")
  CALL OK(MAXVAL(ABS(ans(1:3, 3) - 3.0_DFP)) .LT. tol, "P2'' = 3")
  CALL OK(MAXVAL(ABS(ans(1:3, 4) - 15.0_DFP * x)) .LT. tol, "P3'' = 15x")
  CALL OK(ALL(ans(4, :) .EQ. mark) .AND. ALL(ans(:, 5) .EQ. mark), &
          "entries outside nrow and ncol are not changed")
END BLOCK
END PROGRAM main

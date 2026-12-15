!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoLaplacianEvalAll_ sizes and values

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoLaplacianEvalAll_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP

! Test 1: many points, ans larger than needed
BLOCK
  REAL(DFP) :: x(3), y(4, 4)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  y = mark
  nrow = -1
  ncol = -1
  CALL UnscaledLobattoLaplacianEvalAll_(n=2_I4B, x=x, ans=y, nrow=nrow, &
                                        ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3, "nrow and ncol")
  CALL OK(MAXVAL(ABS(y(1:3, 1:2))) .LT. tol, "degrees 0 and 1")
  CALL OK(MAXVAL(ABS(y(1:3, 3) - 1.0_DFP)) .LT. tol, "degree 2")
  CALL OK(ALL(y(4, :) .EQ. mark) .AND. ALL(y(:, 4) .EQ. mark), &
          "entries outside nrow and ncol are not changed")
END BLOCK

! Test 2: one point, n = 3
BLOCK
  REAL(DFP) :: y(6)
  INTEGER(I4B) :: tsize
  y = mark
  tsize = -1
  CALL UnscaledLobattoLaplacianEvalAll_(n=3_I4B, x=0.5_DFP, ans=y, &
                                        tsize=tsize)
  CALL OK(tsize .EQ. 4, "tsize")
  CALL OK(MAXVAL(ABS(y(1:4) - [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.5_DFP])) &
          .LT. tol, "one point")
  CALL OK(ALL(y(5:6) .EQ. mark), "entries after tsize are not changed")
END BLOCK
END PROGRAM main

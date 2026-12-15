!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Second derivatives of the Lobatto polynomials, without allocation

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoLaplacianEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: unused = -99.0_DFP

! Test 1: several points, n = 3, ans larger than needed
BLOCK
  REAL(DFP) :: y(3, 5), x(2)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.25_DFP]
  nrow = -1
  ncol = -1
  y = unused
  CALL LobattoLaplacianEvalAll_(n=3_I4B, x=x, ans=y, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 4_I4B, "nrow and ncol")
  CALL OK(MAXVAL(ABS(y(1:2, 1:2))) .LT. tol, "degrees 0 and 1")
  CALL OK(MAXVAL(ABS(y(1:2, 3) - SQRT(1.5_DFP))) .LT. tol, "degree 2")
  CALL OK(MAXVAL(ABS(y(1:2, 4) - 3.0_DFP * SQRT(2.5_DFP) * x)) .LT. tol, &
          "degree 3")
  CALL OK(ALL(y(3, :) .EQ. unused) .AND. ALL(y(:, 5) .EQ. unused), &
          "entries outside nrow and ncol are not changed")
END BLOCK

! Test 2: one point, n = 3
BLOCK
  REAL(DFP) :: y(6)
  INTEGER(I4B) :: tsize
  tsize = -1
  y = unused
  CALL LobattoLaplacianEvalAll_(n=3_I4B, x=0.5_DFP, ans=y, tsize=tsize)
  CALL OK(tsize .EQ. 4_I4B, "tsize")
  CALL OK(MAXVAL(ABS(y(1:4) - [0.0_DFP, 0.0_DFP, SQRT(1.5_DFP), &
                               1.5_DFP * SQRT(2.5_DFP)])) .LT. tol, &
          "one point")
  CALL OK(ALL(y(5:6) .EQ. unused), "entries after tsize are not changed")
END BLOCK

END PROGRAM main

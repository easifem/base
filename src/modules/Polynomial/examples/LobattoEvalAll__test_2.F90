!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoEvalAll_ at one point, and with storage that is too large

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: unused = -99.0_DFP

! Test 1: one point, n = 3
BLOCK
  REAL(DFP) :: y(6), x
  INTEGER(I4B) :: tsize
  x = 0.5_DFP
  y = unused
  CALL LobattoEvalAll_(n=3_I4B, x=x, ans=y, tsize=tsize)
  CALL OK(tsize .EQ. 4_I4B, "n=3: tsize is 4")
  CALL OK(ABS(y(1) - 0.25_DFP) .LT. tol, "degree 0")
  CALL OK(ABS(y(2) - 0.75_DFP) .LT. tol, "degree 1")
  CALL OK(ABS(y(3) - SQRT(1.5_DFP) * 0.5_DFP * (x**2 - 1.0_DFP)) .LT. tol, &
          "degree 2")
  CALL OK(ABS(y(4) - SQRT(2.5_DFP) * 0.5_DFP * (x**2 - 1.0_DFP) * x) &
          .LT. tol, "degree 3")
  CALL OK(ALL(y(5:6) .EQ. unused), "entries after tsize are not changed")
END BLOCK

! Test 2: one point, n = 0 and n = 1
BLOCK
  REAL(DFP) :: y(3)
  INTEGER(I4B) :: tsize
  y = unused
  CALL LobattoEvalAll_(n=0_I4B, x=-0.5_DFP, ans=y, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B .AND. ABS(y(1) - 0.75_DFP) .LT. tol, "n=0")
  CALL OK(ALL(y(2:3) .EQ. unused), "n=0: other entries are not changed")
  CALL LobattoEvalAll_(n=1_I4B, x=-0.5_DFP, ans=y, tsize=tsize)
  CALL OK(tsize .EQ. 2_I4B .AND. ABS(y(2) - 0.25_DFP) .LT. tol, "n=1")
  CALL OK(y(3) .EQ. unused, "n=1: other entries are not changed")
END BLOCK

! Test 3: several points, ans larger than needed
BLOCK
  REAL(DFP) :: y(4, 5), x(2)
  INTEGER(I4B) :: nrow, ncol
  x = [-0.5_DFP, 0.25_DFP]
  y = unused
  CALL LobattoEvalAll_(n=2_I4B, x=x, ans=y, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 3_I4B, "nrow and ncol")
  CALL OK(MAXVAL(ABS(y(1:2, 3) - SQRT(1.5_DFP) * 0.5_DFP &
                     * (x**2 - 1.0_DFP))) .LT. tol, "column of degree 2")
  CALL OK(ALL(y(3:4, :) .EQ. unused) .AND. ALL(y(:, 4:5) .EQ. unused), &
          "entries outside nrow and ncol are not changed")
END BLOCK

! Test 4: no points
BLOCK
  REAL(DFP) :: y(1, 3), x(0)
  INTEGER(I4B) :: nrow, ncol
  y = unused
  CALL LobattoEvalAll_(n=2_I4B, x=x, ans=y, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 3_I4B, "no points: size")
  CALL OK(ALL(y .EQ. unused), "no points: ans is not changed")
END BLOCK

END PROGRAM main

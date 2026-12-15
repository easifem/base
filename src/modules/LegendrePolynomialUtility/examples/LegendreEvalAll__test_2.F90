!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreEvalAll_ at one point and with larger buffers

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreEvalAll_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: unused = -99.0_DFP

! Test 1: one point, buffer larger than n+1
BLOCK
  REAL(DFP) :: x, ans(6), expected(4)
  INTEGER(I4B) :: tsize

  x = 0.3_DFP
  ans = unused
  CALL LegendreEvalAll_(n=3_I4B, x=x, ans=ans, tsize=tsize)

  expected(1) = 1.0_DFP
  expected(2) = x
  expected(3) = 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)
  expected(4) = 0.5_DFP * (5.0_DFP * x**3 - 3.0_DFP * x)

  CALL OK(tsize .EQ. 4_I4B, "tsize is n+1")
  CALL OK(ALL(ABS(ans(1:4) - expected) .LT. tol), "P0 to P3 at x=0.3")
  CALL OK(ALL(ABS(ans(5:6) - unused) .LT. tol), &
          "entries after tsize are not changed")
END BLOCK

! Test 2: one point, n=0 and negative n
BLOCK
  REAL(DFP) :: ans(2)
  INTEGER(I4B) :: tsize

  ans = unused
  CALL LegendreEvalAll_(n=0_I4B, x=0.3_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B, "tsize is 1 for n=0")
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "P0 is 1")

  CALL LegendreEvalAll_(n=-1_I4B, x=0.3_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0_I4B, "tsize is 0 for negative n")
END BLOCK

! Test 3: many points, buffer larger than needed
BLOCK
  REAL(DFP) :: x(2), ans(4, 5)
  INTEGER(I4B) :: nrow, ncol

  x = [-0.5_DFP, 0.5_DFP]
  ans = unused
  CALL LegendreEvalAll_(n=2_I4B, x=x, ans=ans, nrow=nrow, ncol=ncol)

  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 3_I4B, "nrow and ncol")
  CALL OK(ALL(ABS(ans(1:2, 2) - x) .LT. tol), "second column is P1")
  CALL OK(ALL(ABS(ans(3:4, :) - unused) .LT. tol) .AND. &
          ALL(ABS(ans(:, 4:5) - unused) .LT. tol), &
          "entries outside nrow and ncol are not changed")
END BLOCK

END PROGRAM main

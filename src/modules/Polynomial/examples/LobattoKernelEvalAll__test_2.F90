!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: LobattoKernelEvalAll_ writes only the active part of ans
!
! The storage `ans` is larger than needed and filled with -99. The
! routine changes only `ans(1:nrow, 0:n)`, and these entries equal the
! result of the function form `LobattoKernelEvalAll`.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoKernelEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoKernelEvalAll_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: fill = -99.0_DFP
INTEGER(I4B), PARAMETER :: n = 3_I4B

! Test 1: extra rows and columns stay unchanged
BLOCK
  REAL(DFP) :: x(4), ans(6, 0:5), expected(4, 0:n)
  INTEGER(I4B) :: nrow, ncol

  x = [-1.0_DFP, -0.5_DFP, 0.25_DFP, 1.0_DFP]
  ans = fill

  CALL LobattoKernelEvalAll_(n=n, x=x, ans=ans, nrow=nrow, ncol=ncol)
  expected = LobattoKernelEvalAll(n=n, x=x)

  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. n + 1, "nrow and ncol")
  CALL OK(ALL(ABS(ans(1:4, 0:n) - expected) .LT. tol), &
          "active part equals the function form")
  CALL OK(ALL(ans(5:6, :) .EQ. fill), "extra rows unchanged")
  CALL OK(ALL(ans(:, n + 1:) .EQ. fill), "extra columns unchanged")
END BLOCK

END PROGRAM main

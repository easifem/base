!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Evaluate all first derivatives into given storage.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoGradientEvalAll_
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: one point, the entries after tsize do not change
BLOCK
  REAL(DFP), PARAMETER :: x = -0.4_DFP
  REAL(DFP) :: y(6), expected(4)
  INTEGER(I4B) :: tsize

  expected(1) = -0.5_DFP
  expected(2) = 0.5_DFP
  expected(3) = x
  expected(4) = 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)

  y = -100.0_DFP
  CALL UnscaledLobattoGradientEvalAll_(n=3_I4B, x=x, ans=y, tsize=tsize)
  CALL OK(tsize .EQ. 4, "one point, tsize")
  CALL OK(MAXVAL(ABS(y(1:4) - expected)) .LT. tol, "one point, values")
  CALL OK(ALL(y(5:6) .EQ. -100.0_DFP), "one point, rest not changed")
END BLOCK

! Test 2: one point, lowest degrees
BLOCK
  REAL(DFP) :: y(2)
  INTEGER(I4B) :: tsize

  CALL UnscaledLobattoGradientEvalAll_(n=0_I4B, x=0.5_DFP, ans=y, &
                                       tsize=tsize)
  CALL OK(tsize .EQ. 1 .AND. ABS(y(1) + 0.5_DFP) .LT. tol, "n = 0")

  CALL UnscaledLobattoGradientEvalAll_(n=1_I4B, x=0.5_DFP, ans=y, &
                                       tsize=tsize)
  CALL OK(tsize .EQ. 2 .AND. ABS(y(1) + 0.5_DFP) .LT. tol .AND. &
          ABS(y(2) - 0.5_DFP) .LT. tol, "n = 1")
END BLOCK

! Test 3: many points, storage larger than the result
BLOCK
  REAL(DFP) :: x(3), y(5, 6)
  INTEGER(I4B) :: nrow, ncol

  x = [-0.5_DFP, 0.25_DFP, 1.0_DFP]
  y = -100.0_DFP
  CALL UnscaledLobattoGradientEvalAll_(n=3_I4B, x=x, ans=y, nrow=nrow, &
                                       ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 4, "many points, nrow and ncol")
  CALL OK(MAXVAL(ABS(y(1:3, 4) - 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP))) &
          .LT. tol, "many points, degree three")
  CALL OK(ALL(y(4:5, :) .EQ. -100.0_DFP) .AND. &
          ALL(y(:, 5:6) .EQ. -100.0_DFP), "many points, rest not changed")
END BLOCK
END PROGRAM main

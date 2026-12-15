!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoEvalAll at one point, for degrees 0, 1 and 10

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: Lobatto0
USE LobattoPolynomialUtility, ONLY: Lobatto1
USE LobattoPolynomialUtility, ONLY: Lobatto10
USE LobattoPolynomialUtility, ONLY: Lobatto2
USE LobattoPolynomialUtility, ONLY: Lobatto3
USE LobattoPolynomialUtility, ONLY: Lobatto4
USE LobattoPolynomialUtility, ONLY: Lobatto5
USE LobattoPolynomialUtility, ONLY: Lobatto6
USE LobattoPolynomialUtility, ONLY: Lobatto7
USE LobattoPolynomialUtility, ONLY: Lobatto8
USE LobattoPolynomialUtility, ONLY: Lobatto9
USE LobattoPolynomialUtility, ONLY: LobattoEval
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 0 gives only the first endpoint function
BLOCK
  REAL(DFP) :: y(1)
  y = LobattoEvalAll(n=0_I4B, x=0.5_DFP)
  CALL OK(ABS(y(1) - 0.25_DFP) .LT. tol, "n=0 at x=0.5")
END BLOCK

! Test 2: n = 1 gives both endpoint functions
BLOCK
  REAL(DFP) :: y(2)
  y = LobattoEvalAll(n=1_I4B, x=0.5_DFP)
  CALL OK(MAXVAL(ABS(y - [0.25_DFP, 0.75_DFP])) .LT. tol, "n=1 at x=0.5")
END BLOCK

! Test 3: n = 10 agrees with the functions of fixed degree
BLOCK
  REAL(DFP) :: y(11), x
  x = 0.3_DFP
  y = LobattoEvalAll(n=10_I4B, x=x)
  CALL OK(ABS(y(1) - Lobatto0(x)) .LT. tol, "degree 0")
  CALL OK(ABS(y(2) - Lobatto1(x)) .LT. tol, "degree 1")
  CALL OK(ABS(y(3) - Lobatto2(x)) .LT. tol, "degree 2")
  CALL OK(ABS(y(4) - Lobatto3(x)) .LT. tol, "degree 3")
  CALL OK(ABS(y(5) - Lobatto4(x)) .LT. tol, "degree 4")
  CALL OK(ABS(y(6) - Lobatto5(x)) .LT. tol, "degree 5")
  CALL OK(ABS(y(7) - Lobatto6(x)) .LT. tol, "degree 6")
  CALL OK(ABS(y(8) - Lobatto7(x)) .LT. tol, "degree 7")
  CALL OK(ABS(y(9) - Lobatto8(x)) .LT. tol, "degree 8")
  CALL OK(ABS(y(10) - Lobatto9(x)) .LT. tol, "degree 9")
  CALL OK(ABS(y(11) - Lobatto10(x)) .LT. tol, "degree 10")
END BLOCK

! Test 4: values at the endpoints
BLOCK
  REAL(DFP) :: y(7)
  y = LobattoEvalAll(n=6_I4B, x=-1.0_DFP)
  CALL OK(ABS(y(1) - 1.0_DFP) .LT. tol .AND. &
          MAXVAL(ABS(y(2:7))) .LT. tol, "x=-1: only the first mode is 1")
  y = LobattoEvalAll(n=6_I4B, x=1.0_DFP)
  CALL OK(ABS(y(2) - 1.0_DFP) .LT. tol .AND. ABS(y(1)) .LT. tol .AND. &
          MAXVAL(ABS(y(3:7))) .LT. tol, "x=1: only the second mode is 1")
END BLOCK

! Test 5: one point and several points give the same values
BLOCK
  REAL(DFP) :: x(3), y(3, 6)
  INTEGER(I4B) :: ii
  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  y = LobattoEvalAll(n=5_I4B, x=x)
  DO ii = 1, 3
    CALL OK(MAXVAL(ABS(y(ii, :) - LobattoEvalAll(n=5_I4B, x=x(ii)))) &
            .LT. tol, "scalar x agrees with vector x")
  END DO
  DO ii = 0, 5
    CALL OK(MAXVAL(ABS(y(:, ii + 1) - LobattoEval(n=ii, x=x))) .LT. tol, &
            "column agrees with LobattoEval")
  END DO
END BLOCK

END PROGRAM main

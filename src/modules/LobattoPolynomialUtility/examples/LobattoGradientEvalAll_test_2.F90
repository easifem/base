!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoGradientEvalAll at one point, for several degrees

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoGradientEval
USE LobattoPolynomialUtility, ONLY: LobattoGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 0 and n = 1 have constant derivatives
BLOCK
  REAL(DFP) :: y1(1), y2(2)
  y1 = LobattoGradientEvalAll(n=0_I4B, x=0.5_DFP)
  CALL OK(ABS(y1(1) + 0.5_DFP) .LT. tol, "n=0")
  y2 = LobattoGradientEvalAll(n=1_I4B, x=0.5_DFP)
  CALL OK(MAXVAL(ABS(y2 - [-0.5_DFP, 0.5_DFP])) .LT. tol, "n=1")
END BLOCK

! Test 2: n = 4 agrees with scaled Legendre polynomials
BLOCK
  REAL(DFP) :: y(5), x
  x = 0.3_DFP
  y = LobattoGradientEvalAll(n=4_I4B, x=x)
  CALL OK(ABS(y(3) - SQRT(1.5_DFP) * x) .LT. tol, "degree 2")
  CALL OK(ABS(y(4) - SQRT(2.5_DFP) * 0.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)) &
          .LT. tol, "degree 3")
  CALL OK(ABS(y(5) - SQRT(3.5_DFP) * 0.5_DFP &
              * (5.0_DFP * x**3 - 3.0_DFP * x)) .LT. tol, "degree 4")
END BLOCK

! Test 3: one point and several points give the same values
BLOCK
  REAL(DFP) :: x(3), y(3, 7)
  INTEGER(I4B) :: ii
  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  y = LobattoGradientEvalAll(n=6_I4B, x=x)
  DO ii = 1, 3
    CALL OK(MAXVAL(ABS(y(ii, :) - LobattoGradientEvalAll(n=6_I4B, &
                                                         x=x(ii)))) &
            .LT. tol, "scalar x agrees with vector x")
  END DO
  DO ii = 0, 6
    CALL OK(MAXVAL(ABS(y(:, ii + 1) - LobattoGradientEval(n=ii, x=x))) &
            .LT. tol, "column agrees with LobattoGradientEval")
  END DO
END BLOCK

END PROGRAM main

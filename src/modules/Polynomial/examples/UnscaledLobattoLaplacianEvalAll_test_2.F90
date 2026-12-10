!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoLaplacianEvalAll against analytic values

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoLaplacianEvalAll
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: many points, n = 4
BLOCK
  REAL(DFP) :: y(3, 5)
  y = UnscaledLobattoLaplacianEvalAll(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(y(:, 1:2))) .LT. tol, "degrees 0 and 1")
  CALL OK(MAXVAL(ABS(y(:, 3) - 1.0_DFP)) .LT. tol, "degree 2")
  CALL OK(MAXVAL(ABS(y(:, 4) - 3.0_DFP * x)) .LT. tol, "degree 3")
  CALL OK(MAXVAL(ABS(y(:, 5) - (7.5_DFP * x**2 - 1.5_DFP))) .LT. tol, &
          "degree 4")
END BLOCK

! Test 2: one point, n = 3
BLOCK
  REAL(DFP) :: y(4)
  y = UnscaledLobattoLaplacianEvalAll(n=3_I4B, x=0.5_DFP)
  CALL OK(MAXVAL(ABS(y - [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.5_DFP])) &
          .LT. tol, "one point")
END BLOCK
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Second derivatives of the Lobatto polynomials up to degree n

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoLaplacianEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x(3) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: several points, n = 4
BLOCK
  REAL(DFP) :: y(3, 5)
  y = LobattoLaplacianEvalAll(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(y(:, 1:2))) .LT. tol, "degrees 0 and 1")
  CALL OK(MAXVAL(ABS(y(:, 3) - SQRT(1.5_DFP))) .LT. tol, "degree 2")
  CALL OK(MAXVAL(ABS(y(:, 4) - 3.0_DFP * SQRT(2.5_DFP) * x)) .LT. tol, &
          "degree 3")
  CALL OK(MAXVAL(ABS(y(:, 5) - 0.5_DFP * SQRT(3.5_DFP) &
                     * (15.0_DFP * x**2 - 3.0_DFP))) .LT. tol, "degree 4")
END BLOCK

! Test 2: one point, n = 3
BLOCK
  REAL(DFP) :: y(4)
  y = LobattoLaplacianEvalAll(n=3_I4B, x=0.5_DFP)
  CALL OK(MAXVAL(ABS(y - [0.0_DFP, 0.0_DFP, SQRT(1.5_DFP), &
                          1.5_DFP * SQRT(2.5_DFP)])) .LT. tol, &
          "one point")
END BLOCK

! Test 3: n = 0
BLOCK
  REAL(DFP) :: y(3, 1)
  y = LobattoLaplacianEvalAll(n=0_I4B, x=x)
  CALL OK(MAXVAL(ABS(y)) .LT. tol, "n=0")
END BLOCK

END PROGRAM main

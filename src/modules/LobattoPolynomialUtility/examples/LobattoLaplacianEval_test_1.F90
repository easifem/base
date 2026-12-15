!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Second derivative of one Lobatto polynomial

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoLaplacianEval
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x(3) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: degrees 0 and 1 are linear
BLOCK
  REAL(DFP) :: y(3)
  y = LobattoLaplacianEval(n=0_I4B, x=x)
  CALL OK(MAXVAL(ABS(y)) .LT. tol, "degree 0")
  y = LobattoLaplacianEval(n=1_I4B, x=x)
  CALL OK(MAXVAL(ABS(y)) .LT. tol, "degree 1")
END BLOCK

! Test 2: degrees 2, 3 and 4
BLOCK
  REAL(DFP) :: y(3)
  y = LobattoLaplacianEval(n=2_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - SQRT(1.5_DFP))) .LT. tol, "degree 2")
  y = LobattoLaplacianEval(n=3_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - 3.0_DFP * SQRT(2.5_DFP) * x)) .LT. tol, &
          "degree 3")
  y = LobattoLaplacianEval(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(y - 0.5_DFP * SQRT(3.5_DFP) &
                     * (15.0_DFP * x**2 - 3.0_DFP))) .LT. tol, "degree 4")
END BLOCK

! Test 3: one point
CALL OK(ABS(LobattoLaplacianEval(n=3_I4B, x=0.5_DFP) &
            - 1.5_DFP * SQRT(2.5_DFP)) .LT. tol, "degree 3 at one point")

END PROGRAM main

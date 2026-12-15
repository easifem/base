!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: UnscaledLobattoNormSQR returns the squared L2 norm
!
! The two end functions (n = 0 and n = 1) give 2/3. For n >= 2 the
! value is 4 / ((2n - 3)(2n - 1)(2n + 1)).

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoNormSQR

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: end functions
BLOCK
  CALL OK(ABS(UnscaledLobattoNormSQR(n=0_I4B) - 2.0_DFP / 3.0_DFP) &
          .LT. tol, "n = 0 gives 2/3")
  CALL OK(ABS(UnscaledLobattoNormSQR(n=1_I4B) - 2.0_DFP / 3.0_DFP) &
          .LT. tol, "n = 1 gives 2/3")
END BLOCK

! Test 2: bubble functions, 4 / ((2n - 3)(2n - 1)(2n + 1))
BLOCK
  CALL OK(ABS(UnscaledLobattoNormSQR(n=2_I4B) - 4.0_DFP / 15.0_DFP) &
          .LT. tol, "n = 2 gives 4/15")
  CALL OK(ABS(UnscaledLobattoNormSQR(n=3_I4B) - 4.0_DFP / 105.0_DFP) &
          .LT. tol, "n = 3 gives 4/105")
END BLOCK

END PROGRAM main

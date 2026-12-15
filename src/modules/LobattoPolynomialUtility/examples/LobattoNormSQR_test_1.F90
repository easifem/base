!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: LobattoNormSQR returns the squared L2 norm of a Lobatto polynomial
!
! The two end functions (n = 0 and n = 1) give 2/3. For n >= 2 the
! value is 2 / ((2n - 3)(2n + 1)).

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoNormSQR
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: end functions
BLOCK
  CALL OK(ABS(LobattoNormSQR(n=0_I4B) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "n = 0 gives 2/3")
  CALL OK(ABS(LobattoNormSQR(n=1_I4B) - 2.0_DFP / 3.0_DFP) .LT. tol, &
          "n = 1 gives 2/3")
END BLOCK

! Test 2: bubble functions, 2 / ((2n - 3)(2n + 1))
BLOCK
  CALL OK(ABS(LobattoNormSQR(n=2_I4B) - 2.0_DFP / 5.0_DFP) .LT. tol, &
          "n = 2 gives 2/5")
  CALL OK(ABS(LobattoNormSQR(n=3_I4B) - 2.0_DFP / 21.0_DFP) .LT. tol, &
          "n = 3 gives 2/21")
END BLOCK

END PROGRAM main

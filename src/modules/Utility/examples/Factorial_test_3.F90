!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Factorial of integers that do not fit in INTEGER(I4B)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MiscUtility, ONLY: Factorial
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: 13! is the first factorial that does not fit in a 4-byte integer
CALL Check(13_I4B, 6227020800.0_DFP, "13!")
CALL Check(14_I4B, 87178291200.0_DFP, "14!")
CALL Check(20_I4B, 2432902008176640000.0_DFP, "20!")

! Test 2: large integers, compared with the Gamma function
CALL Check(30_I4B, GAMMA(31.0_DFP), "30!")
CALL Check(100_I4B, GAMMA(101.0_DFP), "100!")

CONTAINS

SUBROUTINE Check(n, want, msg)
  INTEGER(I4B), INTENT(IN) :: n
  !! argument of Factorial
  REAL(DFP), INTENT(IN) :: want
  !! expected value
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check

  CALL OK(ABS(Factorial(n) / want - 1.0_DFP) .LT. tol, msg)
END SUBROUTINE Check
END PROGRAM main

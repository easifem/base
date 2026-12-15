!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Factorial of an integer

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MiscUtility, ONLY: Factorial
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B) :: n

CALL OK(ABS(Factorial(0_I4B) - 1.0_DFP) .LT. tol, "0! = 1")
CALL OK(ABS(Factorial(1_I4B) - 1.0_DFP) .LT. tol, "1! = 1")
CALL OK(ABS(Factorial(5_I4B) - 120.0_DFP) .LT. tol, "5! = 120")
CALL OK(ABS(Factorial(10_I4B) - 3628800.0_DFP) .LT. tol, &
        "10! = 3628800")
CALL OK(ABS(Factorial(12_I4B) - 479001600.0_DFP) .LT. tol, &
        "12! = 479001600")

! n! = n (n-1)!
n = 7_I4B
CALL OK(ABS(Factorial(n) - n * Factorial(n - 1_I4B)) .LT. tol, &
        "n! = n (n-1)!")

END PROGRAM main

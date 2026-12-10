!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1NormSQRRatio is 1/2 for n=0 and 1 for n>=1

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1NormSQRRatio
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: found

! Test 1: n=0, h_1 / h_0 = (pi/2) / pi = 1/2
found = Chebyshev1NormSQRRatio(n=0_I4B)
CALL OK(ABS(found - 0.5_DFP) .LT. tol, "n=0")

! Test 2: n=1, h_2 / h_1 = 1
found = Chebyshev1NormSQRRatio(n=1_I4B)
CALL OK(ABS(found - 1.0_DFP) .LT. tol, "n=1")

! Test 3: n=5, h_6 / h_5 = 1
found = Chebyshev1NormSQRRatio(n=5_I4B)
CALL OK(ABS(found - 1.0_DFP) .LT. tol, "n=5")
END PROGRAM main

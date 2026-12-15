!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1NormSQRRatio against Chebyshev1NormSQR

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1NormSQR
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1NormSQRRatio
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: expected

! Test 1: n=0, the two norms differ by a factor of two
expected = Chebyshev1NormSQR(n=1_I4B) / Chebyshev1NormSQR(n=0_I4B)
CALL OK(ABS(Chebyshev1NormSQRRatio(n=0_I4B) - expected) .LT. tol, "n=0")

! Test 2: n=1, the two norms are equal
expected = Chebyshev1NormSQR(n=2_I4B) / Chebyshev1NormSQR(n=1_I4B)
CALL OK(ABS(Chebyshev1NormSQRRatio(n=1_I4B) - expected) .LT. tol, "n=1")
END PROGRAM main

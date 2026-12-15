!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: GetUltrasphericalRecurrenceCoeff at lambda = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: GetUltrasphericalRecurrenceCoeff
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: lambda = 0 gives the monic Chebyshev coefficients
! beta = [pi, 1/2, 1/4, 1/4], alpha = 0
BLOCK
  REAL(DFP) :: alphaCoeff(0:3), betaCoeff(0:3), expected(0:3)

  expected = [4.0_DFP * ATAN(1.0_DFP), 0.5_DFP, 0.25_DFP, 0.25_DFP]

  CALL GetUltrasphericalRecurrenceCoeff(n=4_I4B, lambda=0.0_DFP, &
                                alphaCoeff=alphaCoeff, betaCoeff=betaCoeff)

  CALL OK(ALL(alphaCoeff .EQ. 0.0_DFP), "lambda = 0: alpha is zero")
  CALL OK(MAXVAL(ABS(betaCoeff - expected)) .LT. tol, &
          "lambda = 0: beta = [pi, 1/2, 1/4, 1/4]")
END BLOCK

END PROGRAM main

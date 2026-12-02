!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalBeta for lambda=1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: GetUltrasphericalRecurrenceCoeff
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalBeta
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: mypi = 3.14159265358979324_DFP
INTEGER(I4B) :: n

! Test 1: n=0 is the integral of the weight
CALL OK(ABS(UltrasphericalBeta(n=0_I4B, lambda=lambda) &
            - 0.5_DFP * mypi) .LT. tol, "n=0 is the weight integral")

! Test 2: for lambda=1 all other coefficients are 1/4
DO n = 1, 5
  CALL OK(ABS(UltrasphericalBeta(n=n, lambda=lambda) - 0.25_DFP) &
          .LT. tol, "n>0 is 1/4")
END DO

! Test 3: agrees with GetUltrasphericalRecurrenceCoeff
BLOCK
  REAL(DFP) :: a(0:4), b(0:4)
  CALL GetUltrasphericalRecurrenceCoeff(n=5_I4B, lambda=1.5_DFP, &
                                        alphaCoeff=a, betaCoeff=b)
  DO n = 0, 4
    CALL OK(ABS(UltrasphericalBeta(n=n, lambda=1.5_DFP) - b(n)) &
            .LT. tol, "agrees with GetUltrasphericalRecurrenceCoeff")
  END DO
END BLOCK
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoLeadingCoeff against the monomial expansion

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoLeadingCoeff
USE LobattoPolynomialUtility, ONLY: LobattoMonomialExpansionAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: c(0:10, 0:10)
INTEGER(I4B) :: n

c = LobattoMonomialExpansionAll(n=10_I4B)

! Test 1: degrees 2 to 6
DO n = 2, 6
  CALL OK(ABS(LobattoLeadingCoeff(n=n) - c(n, n)) .LT. tol, &
          "leading coefficient, degrees 2 to 6")
END DO

! Test 2: the endpoint functions (1-x)/2 and (1+x)/2
CALL OK(ABS(LobattoLeadingCoeff(n=0_I4B) + 0.5_DFP) .LT. tol, &
        "n=0: coefficient of x in (1-x)/2")
CALL OK(ABS(LobattoLeadingCoeff(n=1_I4B) - 0.5_DFP) .LT. tol, &
        "n=1: coefficient of x in (1+x)/2")

! Test 3: degrees 7 to 10
DO n = 7, 10
  CALL OK(ABS(LobattoLeadingCoeff(n=n) - c(n, n)) .LT. tol * c(n, n), &
          "leading coefficient, degrees 7 to 10")
END DO

END PROGRAM main

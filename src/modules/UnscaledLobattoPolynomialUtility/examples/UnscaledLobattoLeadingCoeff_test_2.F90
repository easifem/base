!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UnscaledLobattoLeadingCoeff of the endpoint functions

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoLeadingCoeff
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoMonomialExpansionAll
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: n = 0 is (1 - x) / 2, the x coefficient is -1/2
CALL OK(ABS(UnscaledLobattoLeadingCoeff(n=0_I4B) + 0.5_DFP) .LT. tol, &
        "n = 0: -1/2")

! Test 2: n = 1 is (1 + x) / 2, the x coefficient is 1/2
CALL OK(ABS(UnscaledLobattoLeadingCoeff(n=1_I4B) - 0.5_DFP) .LT. tol, &
        "n = 1: 1/2")

! Test 3: the values match the x row of the monomial expansion
BLOCK
  REAL(DFP) :: c(2, 2)
  c = UnscaledLobattoMonomialExpansionAll(n=1_I4B)
  CALL OK(ABS(UnscaledLobattoLeadingCoeff(n=0_I4B) - c(2, 1)) .LT. tol, &
          "n = 0: same as monomial expansion")
  CALL OK(ABS(UnscaledLobattoLeadingCoeff(n=1_I4B) - c(2, 2)) .LT. tol, &
          "n = 1: same as monomial expansion")
END BLOCK

END PROGRAM main

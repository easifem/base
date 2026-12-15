!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Compare monomial expansions with values and leading coefficients.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoEvalAll
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoLeadingCoeff
USE UnscaledLobattoPolynomialUtility, ONLY: UnscaledLobattoMonomialExpansion
USE UnscaledLobattoPolynomialUtility, ONLY: &
  UnscaledLobattoMonomialExpansionAll
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP) :: c(n + 1, n + 1)

c = UnscaledLobattoMonomialExpansionAll(n=n)

! Test 1: the endpoint functions
BLOCK
  REAL(DFP) :: c1(2, 2), expected(2, 2)
  expected(:, 1) = [0.5_DFP, -0.5_DFP]
  expected(:, 2) = [0.5_DFP, 0.5_DFP]
  c1 = UnscaledLobattoMonomialExpansionAll(n=1_I4B)
  CALL OK(MAXVAL(ABS(c1 - expected)) .LT. tol, "n = 1")
  CALL OK(MAXVAL(ABS(c(1:2, 1:2) - expected)) .LT. tol .AND. &
          MAXVAL(ABS(c(3:n + 1, 1:2))) .LT. tol, &
          "n = 6, endpoint functions")
END BLOCK

! Test 2: degree four
BLOCK
  REAL(DFP) :: expected(n + 1)
  expected = 0.0_DFP
  expected(1:5) = [1.0_DFP, 0.0_DFP, -6.0_DFP, 0.0_DFP, 5.0_DFP] / 8.0_DFP
  CALL OK(MAXVAL(ABS(c(:, 5) - expected)) .LT. tol, "degree four")
END BLOCK

! Test 3: the expansions give the same values as UnscaledLobattoEvalAll
BLOCK
  REAL(DFP), PARAMETER :: x = 0.35_DFP
  REAL(DFP) :: powers(n + 1), y(n + 1)
  INTEGER(I4B) :: ii

  DO ii = 0, n
    powers(ii + 1) = x**ii
  END DO
  y = UnscaledLobattoEvalAll(n=n, x=x)
  CALL OK(MAXVAL(ABS(MATMUL(powers, c) - y)) .LT. tol, &
          "same values as UnscaledLobattoEvalAll")
END BLOCK

! Test 4: UnscaledLobattoMonomialExpansion returns the last column
BLOCK
  REAL(DFP) :: c1(n + 1)
  c1 = UnscaledLobattoMonomialExpansion(n=n)
  CALL OK(MAXVAL(ABS(c1 - c(:, n + 1))) .LT. tol, &
          "same as UnscaledLobattoMonomialExpansion")
END BLOCK

! Test 5: the diagonal holds the leading coefficients, degree two to six
BLOCK
  REAL(DFP) :: maxError
  INTEGER(I4B) :: ii

  maxError = 0.0_DFP
  DO ii = 2, n
    maxError = MAX(maxError, &
                   ABS(c(ii + 1, ii + 1) - UnscaledLobattoLeadingCoeff(n=ii)))
  END DO
  CALL OK(maxError .LT. tol, "same as UnscaledLobattoLeadingCoeff")
END BLOCK
END PROGRAM main

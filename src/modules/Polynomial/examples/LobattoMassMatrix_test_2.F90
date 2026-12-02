!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoMassMatrix against numerical integration

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreGaussQuadrature
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoMassMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: nips = 12_I4B
REAL(DFP) :: x(nips), w(nips)
INTEGER(I4B) :: order

CALL LegendreGaussQuadrature(n=nips, pt=x, wt=w)

! Test 1: n = 0 to 8 agree with Gauss integration
DO order = 0, 8
  CALL CheckMass(order)
END DO

CONTAINS

SUBROUTINE CheckMass(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: a(n + 1, n + 1), b(n + 1, n + 1), PP(nips, n + 1)
  INTEGER(I4B) :: ii, jj

  PP = LobattoEvalAll(n=n, x=x)
  DO jj = 1, n + 1
    DO ii = 1, n + 1
      b(ii, jj) = SUM(w * PP(:, ii) * PP(:, jj))
    END DO
  END DO

  a = LobattoMassMatrix(n=n)
  CALL OK(MAXVAL(ABS(a - b)) .LT. tol, &
          "mass matrix agrees with numerical integration")
END SUBROUTINE CheckMass

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoStiffnessMatrix against numerical integration

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreGaussQuadrature
USE LobattoPolynomialUtility, ONLY: LobattoGradientEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoStiffnessMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: nips = 12_I4B
REAL(DFP) :: x(nips), w(nips)
INTEGER(I4B) :: order

CALL LegendreGaussQuadrature(n=nips, pt=x, wt=w)

! Test 1: n = 0 to 8 agree with Gauss integration
DO order = 0, 8
  CALL CheckStiffness(order)
END DO

CONTAINS

SUBROUTINE CheckStiffness(n)
  INTEGER(I4B), INTENT(IN) :: n
  REAL(DFP) :: a(n + 1, n + 1), b(n + 1, n + 1), dPP(nips, n + 1)
  INTEGER(I4B) :: ii, jj

  dPP = LobattoGradientEvalAll(n=n, x=x)
  DO jj = 1, n + 1
    DO ii = 1, n + 1
      b(ii, jj) = SUM(w * dPP(:, ii) * dPP(:, jj))
    END DO
  END DO

  a = LobattoStiffnessMatrix(n=n)
  CALL OK(MAXVAL(ABS(a - b)) .LT. tol, &
          "stiffness matrix agrees with numerical integration")
END SUBROUTINE CheckStiffness

END PROGRAM main

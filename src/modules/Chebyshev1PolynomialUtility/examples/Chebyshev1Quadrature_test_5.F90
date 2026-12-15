!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1Quadrature with GaussLobatto and one point

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: pt(1), wt(1)

! Test 1: n=1 prints an error and gives zeros, not NaN and infinity
pt = 99.0_DFP
wt = 99.0_DFP
CALL Chebyshev1Quadrature(n=1_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussLobatto)
CALL OK(ALL(pt .EQ. 0.0_DFP), "n=1, pt is zero")
CALL OK(ALL(wt .EQ. 0.0_DFP), "n=1, wt is zero")
END PROGRAM main

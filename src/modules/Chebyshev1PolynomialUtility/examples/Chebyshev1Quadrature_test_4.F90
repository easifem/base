!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1Quadrature with an unsupported quadType

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: pt(3), wt(3)

! Test 1: an unsupported quadType prints an error and gives zeros
pt = 99.0_DFP
wt = 99.0_DFP
CALL Chebyshev1Quadrature(n=3_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussChebyshev)
CALL OK(ALL(pt .EQ. 0.0_DFP), "unsupported quadType, pt is zero")
CALL OK(ALL(wt .EQ. 0.0_DFP), "unsupported quadType, wt is zero")
END PROGRAM main

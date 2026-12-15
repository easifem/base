!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1DMatrix with GaussLobatto and one point

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1DMatrix
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: x(0:0), D(0:0, 0:0)

! Test 1: n=0, the derivative of a constant is zero
x = 0.0_DFP
D = 99.0_DFP
D = Chebyshev1DMatrix(n=0_I4B, x=x, quadType=qp%GaussLobatto)
CALL OK(ALL(D .EQ. 0.0_DFP), "n=0, zero matrix")
END PROGRAM main

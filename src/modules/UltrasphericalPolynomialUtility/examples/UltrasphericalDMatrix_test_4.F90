!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UltrasphericalDMatrix with an unsupported quadType

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatrix
IMPLICIT NONE

REAL(DFP) :: x(0:2), D(0:2, 0:2)

! Test 1: a Radau type is not supported, the result is zero
x = [-1.0_DFP, 0.0_DFP, 0.5_DFP]
D = 99.0_DFP
D = UltrasphericalDMatrix(n=2_I4B, lambda=0.5_DFP, x=x, &
                          quadType=qp%GaussRadauLeft)
CALL OK(ALL(D .EQ. 0.0_DFP), "GaussRadauLeft, zero matrix")
END PROGRAM main

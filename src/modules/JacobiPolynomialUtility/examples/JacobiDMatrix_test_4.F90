!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: JacobiDMatrix with an unsupported quadType

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiDMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: x(0:2), D(0:2, 0:2)

! Test 1: a Radau type is not supported, the result is zero
x = [-1.0_DFP, 0.0_DFP, 0.5_DFP]
D = 99.0_DFP
D = JacobiDMatrix(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x, &
                  quadType=qp%GaussRadauLeft)
CALL OK(ALL(D .EQ. 0.0_DFP), "GaussRadauLeft, zero matrix")
END PROGRAM main

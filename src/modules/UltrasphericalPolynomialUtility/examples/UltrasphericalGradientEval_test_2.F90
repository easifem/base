!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: UltrasphericalGradientEval returns zero for negative n

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalGradientEval
IMPLICIT NONE

REAL(DFP) :: x(3), y, v(3)

x = [-0.5_DFP, 0.3_DFP, 0.9_DFP]

! Test 1: one point, n=-1
y = 99.0_DFP
y = UltrasphericalGradientEval(n=-1_I4B, lambda=1.0_DFP, x=0.3_DFP)
CALL OK(y .EQ. 0.0_DFP, "scalar, n=-1")

! Test 2: many points, n=-1
v = 99.0_DFP
v = UltrasphericalGradientEval(n=-1_I4B, lambda=1.0_DFP, x=x)
CALL OK(ALL(v .EQ. 0.0_DFP), "vector, n=-1")
END PROGRAM main

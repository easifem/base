!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: JacobiGaussRadauQuadrature one point rule, n = 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGaussRadauQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: pt(1), wt(1)

! Test 1: left end point, weight (1-x), integral 2
CALL JacobiGaussRadauQuadrature(a=-1.0_DFP, n=0_I4B, alpha=1.0_DFP, &
                                beta=0.0_DFP, pt=pt, wt=wt)
CALL OK(ABS(pt(1) + 1.0_DFP) .LT. tol, "a=-1, point")
CALL OK(ABS(wt(1) - 2.0_DFP) .LT. tol, "a=-1, weight")

! Test 2: right end point, weight (1-x)(1+x), integral 4/3
CALL JacobiGaussRadauQuadrature(a=1.0_DFP, n=0_I4B, alpha=1.0_DFP, &
                                beta=1.0_DFP, pt=pt, wt=wt)
CALL OK(ABS(pt(1) - 1.0_DFP) .LT. tol, "a=1, point")
CALL OK(ABS(wt(1) - 4.0_DFP / 3.0_DFP) .LT. tol, "a=1, weight")
END PROGRAM main

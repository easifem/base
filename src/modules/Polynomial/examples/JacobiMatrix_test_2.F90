!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: JacobiMatrix with a nonzero diagonal, size one and large buffers

PROGRAM main
USE GlobalData, ONLY: DFP
USE OrthogonalPolynomialUtility, ONLY: JacobiMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: the routine skips betaCoeff(0), buffers may be larger
BLOCK
  REAL(DFP) :: a(0:2), b(0:2), d(5), e(5)

  a = [1.0_DFP, -2.0_DFP, 3.0_DFP]
  b = [100.0_DFP, 4.0_DFP, 9.0_DFP]
  CALL JacobiMatrix(alphaCoeff=a, betaCoeff=b, D=d, E=e)
  CALL OK(ALL(ABS(d(1:3) - a) .LT. tol), "diagonal is alphaCoeff")
  CALL OK(ALL(ABS(e(1:2) - [2.0_DFP, 3.0_DFP]) .LT. tol), &
          "off diagonal is the square root of betaCoeff(1:)")
END BLOCK

! Test 2: one coefficient, the off diagonal is empty
BLOCK
  REAL(DFP) :: a(0:0), b(0:0), d(1), e(0)

  a = 0.25_DFP
  b = 2.0_DFP
  CALL JacobiMatrix(alphaCoeff=a, betaCoeff=b, D=d, E=e)
  CALL OK(ABS(d(1) - 0.25_DFP) .LT. tol, "size one: diagonal")
END BLOCK

END PROGRAM main

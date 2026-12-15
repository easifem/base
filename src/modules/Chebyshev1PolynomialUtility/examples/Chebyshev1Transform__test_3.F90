!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1Transform_ from nodal values only

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP
INTEGER(I4B), PARAMETER :: n = 3
INTEGER(I4B) :: tsize

! Test 1: only entries 0 to n are written
BLOCK
  REAL(DFP) :: x(0:n), ans(0:n + 1)
  CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=qp%Gauss)
  ans = mark
  CALL Chebyshev1Transform_(n=n, coeff=0.0_DFP * x + 1.0_DFP, &
                            quadType=qp%Gauss, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. n + 1, "tsize is n+1")
  CALL OK(ABS(ans(0) - 1.0_DFP) .LT. tol, "old ans(0) is not reused")
  CALL OK(ans(n + 1) .EQ. mark, "ans(n+1) is untouched")
END BLOCK

! Test 2: more Gauss points than modes
BLOCK
  REAL(DFP) :: x(0:n + 2), ans(0:n)
  CALL Chebyshev1Quadrature(n=n + 3_I4B, pt=x, quadType=qp%Gauss)
  ans = 0.0_DFP
  CALL Chebyshev1Transform_(n=n, coeff=0.0_DFP * x + 1.0_DFP, &
                            quadType=qp%Gauss, ans=ans(0:n), tsize=tsize)
  CALL OK(ABS(ans(0) - 1.0_DFP) .LT. tol, "n+3 Gauss points, constant")
END BLOCK
END PROGRAM main

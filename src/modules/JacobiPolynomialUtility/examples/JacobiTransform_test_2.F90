!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiTransform with a function and for alpha /= beta

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiQuadrature
USE JacobiPolynomialUtility, ONLY: JacobiTransform
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
PROCEDURE(iface_1DFunction), POINTER :: f

f => Square

! Test 1: f(x) = x**2 on [0, 2] with alpha = beta = 0
BLOCK
  REAL(DFP) :: ans(0:n), expected(0:n)
  expected = [4.0_DFP / 3.0_DFP, 2.0_DFP, 2.0_DFP / 3.0_DFP]
  ans = JacobiTransform(n=n, alpha=0.0_DFP, beta=0.0_DFP, f=f, &
                        quadType=Gauss, x1=0.0_DFP, x2=2.0_DFP)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Function, Gauss, alpha=beta=0")
  ans = JacobiTransform(n=n, alpha=0.0_DFP, beta=0.0_DFP, f=f, &
                        quadType=GaussLobatto, x1=0.0_DFP, x2=2.0_DFP)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Function, GaussLobatto, alpha=beta=0")
END BLOCK

! Test 2: f(x) = x**2 on [0, 2] with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(0:n), expected(0:n)
  expected = [2.0_DFP / 3.0_DFP, 16.0_DFP / 15.0_DFP, 0.4_DFP]
  ans = JacobiTransform(n=n, alpha=1.0_DFP, beta=0.0_DFP, f=f, &
                        quadType=Gauss, x1=0.0_DFP, x2=2.0_DFP)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Function, Gauss, alpha=1, beta=0")
END BLOCK

! Test 3: nodal values with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(0:n), x(0:n), w(0:n), coeff(0:n)
  CALL JacobiQuadrature(n=n + 1, alpha=1.0_DFP, beta=0.0_DFP, pt=x, &
                        wt=w, quadType=Gauss)
  coeff = 2.5_DFP * x * x + x - 0.5_DFP
  ans = JacobiTransform(n=n, alpha=1.0_DFP, beta=0.0_DFP, coeff=coeff, &
                        x=x, w=w, quadType=Gauss)
  CALL OK(MAXVAL(ABS(ans - [0.0_DFP, 0.0_DFP, 1.0_DFP])) .LT. tol, &
          "Nodal values, Gauss, alpha=1, beta=0")
END BLOCK

CONTAINS

PURE FUNCTION Square(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION Square

END PROGRAM main

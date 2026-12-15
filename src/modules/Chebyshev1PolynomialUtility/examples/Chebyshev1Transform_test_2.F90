!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1Transform of a callback function

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: ans(0:2)
PROCEDURE(iface_1DFunction), POINTER :: f

f => Square

! Test 1: x**2 on the reference interval is T0/2 + T2/2
ans = Chebyshev1Transform(n=2_I4B, f=f, quadType=qp%Gauss, &
                          x1=-1.0_DFP, x2=1.0_DFP)
CALL OK(MAXVAL(ABS(ans - [0.5_DFP, 0.0_DFP, 0.5_DFP])) .LT. tol, &
        "Gauss on [-1,1]")

! Test 2: the same with Gauss-Lobatto nodes, where T2 needs its own norm
ans = Chebyshev1Transform(n=2_I4B, f=f, quadType=qp%GaussLobatto, &
                          x1=-1.0_DFP, x2=1.0_DFP)
CALL OK(MAXVAL(ABS(ans - [0.5_DFP, 0.0_DFP, 0.5_DFP])) .LT. tol, &
        "Gauss-Lobatto on [-1,1]")

! Test 3: on [0,2] the function is (1+t)**2 in the reference coordinate
ans = Chebyshev1Transform(n=2_I4B, f=f, quadType=qp%Gauss, &
                          x1=0.0_DFP, x2=2.0_DFP)
CALL OK(MAXVAL(ABS(ans - [1.5_DFP, 2.0_DFP, 0.5_DFP])) .LT. tol, &
        "Gauss on [0,2]")

CONTAINS

PURE FUNCTION Square(x) RESULT(y)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: y
  y = x * x
END FUNCTION Square

END PROGRAM main

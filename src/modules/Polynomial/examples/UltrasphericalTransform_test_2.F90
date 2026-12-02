!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalTransform with a user function

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalTransform
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: expected(0:2) = [1.0_DFP, -2.0_DFP, 0.5_DFP]
PROCEDURE(iface_1DFunction), POINTER :: f

! Test 1: the reference domain, Gauss points
BLOCK
  REAL(DFP) :: ans(0:2)
  f => func1
  ans = UltrasphericalTransform(n=2_I4B, lambda=lambda, f=f, &
                                quadType=qp%Gauss, x1=-1.0_DFP, &
                                x2=1.0_DFP)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "Gauss, [-1, 1]")
END BLOCK

! Test 2: the reference domain, Gauss Lobatto points
BLOCK
  REAL(DFP) :: ans(0:2)
  f => func1
  ans = UltrasphericalTransform(n=2_I4B, lambda=lambda, f=f, &
                                quadType=qp%GaussLobatto, &
                                x1=-1.0_DFP, x2=1.0_DFP)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "GaussLobatto, [-1, 1]")
END BLOCK

! Test 3: the domain [2, 6], the same expansion in the mapped coordinate
BLOCK
  REAL(DFP) :: ans(0:2)
  f => func2
  ans = UltrasphericalTransform(n=2_I4B, lambda=lambda, f=f, &
                                quadType=qp%Gauss, x1=2.0_DFP, &
                                x2=6.0_DFP)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "Gauss, [2, 6]")
END BLOCK

CONTAINS

PURE FUNCTION func1(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 1.0_DFP - 4.0_DFP * x + 0.5_DFP * (4.0_DFP * x**2 - 1.0_DFP)
END FUNCTION func1

PURE FUNCTION func2(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = func1((x - 4.0_DFP) * 0.5_DFP)
END FUNCTION func2

END PROGRAM main

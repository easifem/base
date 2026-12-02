!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalTransform_ with nodal values and functions

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalTransform_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: expected(3) = [1.0_DFP, -2.0_DFP, 0.5_DFP]

! Test 1: user function on [-1, 1]
BLOCK
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(3)
  INTEGER(I4B) :: tsize
  f => func1
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, f=f, &
                                quadType=qp%Gauss, x1=-1.0_DFP, &
                                x2=1.0_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "user function: tsize is n+1")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "user function")
END BLOCK

! Test 2: nodal values at Gauss points, as many points as modes
BLOCK
  REAL(DFP) :: x(3), w(3), coeff(3), ans(3)
  INTEGER(I4B) :: tsize, ii
  CALL UltrasphericalQuadrature(n=3_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%Gauss)
  DO ii = 1, 3
    coeff(ii) = func1(x(ii))
  END DO
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, coeff=coeff, &
                                x=x, w=w, quadType=qp%Gauss, ans=ans, &
                                tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "nodal values, 3 points")
END BLOCK

! Test 3: nodal values at Gauss points, more points than modes
BLOCK
  REAL(DFP) :: x(5), w(5), coeff(5), ans(3)
  INTEGER(I4B) :: tsize, ii
  CALL UltrasphericalQuadrature(n=5_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%Gauss)
  DO ii = 1, 5
    coeff(ii) = func1(x(ii))
  END DO
  CALL UltrasphericalTransform_(n=2_I4B, lambda=lambda, coeff=coeff, &
                                x=x, w=w, quadType=qp%Gauss, ans=ans, &
                                tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "nodal values, 5 points")
END BLOCK

CONTAINS

PURE FUNCTION func1(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 1.0_DFP - 4.0_DFP * x + 0.5_DFP * (4.0_DFP * x**2 - 1.0_DFP)
END FUNCTION func1

END PROGRAM main

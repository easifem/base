!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LobattoTransform_ with GaussLegendre names and an
!          unsupported quadType

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 3_I4B
PROCEDURE(iface_1DFunction), POINTER :: f
REAL(DFP) :: c(0:n), c0(0:n)
INTEGER(I4B) :: tsize

f => cubic

CALL LobattoTransform_(n=n, f=f, quadType=qp%Gauss, x1=-1.0_DFP, &
                       x2=1.0_DFP, ans=c0, tsize=tsize)

! Test 1: GaussLegendre gives the same result as Gauss
c = 99.0_DFP
CALL LobattoTransform_(n=n, f=f, quadType=qp%GaussLegendre, &
                       x1=-1.0_DFP, x2=1.0_DFP, ans=c, tsize=tsize)
CALL OK(MAXVAL(ABS(c - c0)) .LT. tol, "GaussLegendre")

! Test 2: GaussLegendreLobatto gives the same result as Gauss
c = 99.0_DFP
CALL LobattoTransform_(n=n, f=f, quadType=qp%GaussLegendreLobatto, &
                       x1=-1.0_DFP, x2=1.0_DFP, ans=c, tsize=tsize)
CALL OK(MAXVAL(ABS(c - c0)) .LT. tol, "GaussLegendreLobatto")

! Test 3: an unsupported quadType prints an error and gives zeros
c = 99.0_DFP
CALL LobattoTransform_(n=n, f=f, quadType=qp%GaussChebyshev, &
                       x1=-1.0_DFP, x2=1.0_DFP, ans=c, tsize=tsize)
CALL OK(MAXVAL(ABS(c)) .LT. tol, "unsupported quadType, zeros")

CONTAINS

PURE FUNCTION cubic(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 2.0_DFP - x + 0.5_DFP * x**2 + 0.1_DFP * x**3
END FUNCTION cubic

END PROGRAM main

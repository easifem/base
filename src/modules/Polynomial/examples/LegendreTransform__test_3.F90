!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing LegendreTransform_ for n = 0 with one point Radau
!          and Lobatto data

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
PROCEDURE(iface_1DFunction), POINTER :: f

f => SquareFunc

! Test 1: n = 0, PP is given at one point, quadType is GaussLobatto
! The Lobatto norm correction 2/n is skipped for n = 0, so
! ans(0) = w * f * P0 / 2 = 2 * 3 * 1 / 2 = 3.
BLOCK
  REAL(DFP) :: fval(1), PP(1, 1), wt(1), ans(0:0)
  INTEGER(I4B) :: tsize
  fval = 3.0_DFP
  PP = 1.0_DFP
  wt = 2.0_DFP
  CALL LegendreTransform_(n=0_I4B, coeff=fval, PP=PP, w=wt, &
                          quadType=qp%GaussLobatto, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B, "n=0, GaussLobatto, tsize is 1")
  CALL OK(ABS(ans(0) - 3.0_DFP) .LT. tol, "n=0, GaussLobatto, ans(0)")
END BLOCK

! Test 2: n = 0 with a function and the one point Radau rule
! The point is xi = -1, so x = x1 = 1 and f(x) = 1.
! Then ans(0) = 2 * 1 * 1 / 2 = 1.
BLOCK
  REAL(DFP) :: ans(0:0)
  INTEGER(I4B) :: tsize
  CALL LegendreTransform_(n=0_I4B, f=f, quadType=qp%GaussRadauLeft, &
                          x1=1.0_DFP, x2=2.0_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B, "n=0, GaussRadauLeft, tsize is 1")
  CALL OK(ABS(ans(0) - 1.0_DFP) .LT. tol, "n=0, GaussRadauLeft, ans(0)")
END BLOCK

CONTAINS

PURE FUNCTION SquareFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION SquareFunc

END PROGRAM main

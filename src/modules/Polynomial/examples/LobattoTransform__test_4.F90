!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoTransform_ of a user function with n = 0 and Gauss-Lobatto

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
PROCEDURE(iface_1DFunction), POINTER :: f

f => firstMode

! Test 1: the mode (1-x)/2 has coefficient 1
! The mode of n = 0 is linear, so the integrand is quadratic. Two
! Gauss-Lobatto points integrate only linear functions.
BLOCK
  REAL(DFP) :: c(0:0)
  INTEGER(I4B) :: tsize

  CALL LobattoTransform_(n=0_I4B, f=f, quadType=GaussLobatto, &
                         x1=-1.0_DFP, x2=1.0_DFP, ans=c, tsize=tsize)
  CALL OK(ABS(c(0) - 1.0_DFP) .LT. tol, &
          "n=0, GaussLobatto: coefficient of (1-x)/2")
END BLOCK

CONTAINS

PURE FUNCTION firstMode(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 0.5_DFP * (1.0_DFP - x)
END FUNCTION firstMode

END PROGRAM main

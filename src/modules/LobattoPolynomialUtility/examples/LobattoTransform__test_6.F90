!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LobattoTransform_ of a function with GaussLobatto, n = 0 and 1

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

! Test 1: n = 0, f = 3 (1-x)/2 on [-1, 1] has coefficient 3
f => threeFirstMode
BLOCK
  REAL(DFP) :: c(0:0)
  INTEGER(I4B) :: tsize

  CALL LobattoTransform_(n=0_I4B, f=f, quadType=GaussLobatto, &
                         x1=-1.0_DFP, x2=1.0_DFP, ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 1, "n=0: tsize")
  CALL OK(ABS(c(0) - 3.0_DFP) .LT. tol, "n=0, [-1, 1]: coefficient 3")
END BLOCK

! Test 2: n = 0 on [0, 2], f = (2-x)/2 maps to (1-xi)/2, coefficient 1
f => shiftedMode
BLOCK
  REAL(DFP) :: c(0:0)
  INTEGER(I4B) :: tsize

  CALL LobattoTransform_(n=0_I4B, f=f, quadType=GaussLobatto, &
                         x1=0.0_DFP, x2=2.0_DFP, ans=c, tsize=tsize)
  CALL OK(ABS(c(0) - 1.0_DFP) .LT. tol, "n=0, [0, 2]: coefficient 1")
END BLOCK

! Test 3: n = 1 still works, f = (1-x)/2 + 2 (1+x)/2 gives [1, 2]
f => twoModes
BLOCK
  REAL(DFP) :: c(0:1)
  INTEGER(I4B) :: tsize

  CALL LobattoTransform_(n=1_I4B, f=f, quadType=GaussLobatto, &
                         x1=-1.0_DFP, x2=1.0_DFP, ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 2, "n=1: tsize")
  CALL OK(MAXVAL(ABS(c - [1.0_DFP, 2.0_DFP])) .LT. tol, &
          "n=1: coefficients 1 and 2")
END BLOCK

CONTAINS

PURE FUNCTION threeFirstMode(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 1.5_DFP * (1.0_DFP - x)
END FUNCTION threeFirstMode

PURE FUNCTION shiftedMode(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 0.5_DFP * (2.0_DFP - x)
END FUNCTION shiftedMode

PURE FUNCTION twoModes(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 0.5_DFP * (1.0_DFP - x) + (1.0_DFP + x)
END FUNCTION twoModes

END PROGRAM main

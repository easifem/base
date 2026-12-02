!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoTransform_ of a user function on the interval [x1, x2]

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: GaussRadauLeft
USE GlobalData, ONLY: GaussRadauRight
USE GlobalData, ONLY: I4B
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 3_I4B
REAL(DFP), PARAMETER :: x1 = 1.0_DFP, x2 = 4.0_DFP
REAL(DFP), PARAMETER :: xi(5) = &
  [-1.0_DFP, -0.3_DFP, 0.0_DFP, 0.4_DFP, 1.0_DFP]
PROCEDURE(iface_1DFunction), POINTER :: f

f => cubic

! Test 1: a cubic is recovered with Gauss points
CALL CheckCubic(quadType=Gauss, label="Gauss")

! Test 2: a cubic is recovered with Gauss-Lobatto points
CALL CheckCubic(quadType=GaussLobatto, label="GaussLobatto")

! Test 3: a cubic is recovered with Gauss-Radau points
CALL CheckCubic(quadType=GaussRadauLeft, label="GaussRadauLeft")
CALL CheckCubic(quadType=GaussRadauRight, label="GaussRadauRight")

! Test 4: the mode (1-x)/2 is recovered with n = 0 and Gauss points
BLOCK
  REAL(DFP) :: c(0:0)
  INTEGER(I4B) :: tsize

  f => firstMode
  CALL LobattoTransform_(n=0_I4B, f=f, quadType=Gauss, x1=-1.0_DFP, &
                         x2=1.0_DFP, ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B, "n=0: tsize is 1")
  CALL OK(ABS(c(0) - 1.0_DFP) .LT. tol, "n=0: coefficient")
END BLOCK

CONTAINS

! f(x) on the interval [x1, x2]
PURE FUNCTION cubic(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 2.0_DFP - x + 0.5_DFP * x**2 + 0.1_DFP * x**3
END FUNCTION cubic

PURE FUNCTION firstMode(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = 0.5_DFP * (1.0_DFP - x)
END FUNCTION firstMode

! The modal expansion must agree with the cubic at mapped points
SUBROUTINE CheckCubic(quadType, label)
  INTEGER(I4B), INTENT(IN) :: quadType
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP) :: c(0:n), x, error, PP(SIZE(xi), n + 1)
  INTEGER(I4B) :: tsize, ii

  CALL LobattoTransform_(n=n, f=f, quadType=quadType, x1=x1, x2=x2, &
                         ans=c, tsize=tsize)
  CALL OK(tsize .EQ. n + 1_I4B, label//": tsize is n+1")

  PP = LobattoEvalAll(n=n, x=xi)
  error = 0.0_DFP
  DO ii = 1, SIZE(xi)
    x = 0.5_DFP * ((1.0_DFP - xi(ii)) * x1 + (1.0_DFP + xi(ii)) * x2)
    error = MAX(error, ABS(DOT_PRODUCT(PP(ii, :), c) - cubic(x)))
  END DO
  CALL OK(error .LT. tol, label//": expansion agrees with the cubic")
END SUBROUTINE CheckCubic

END PROGRAM main

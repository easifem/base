!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: BaseType_ToChar for Lobatto and UnscaledLobatto

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseType_ToChar
USE BaseType, ONLY: poly => TypePolynomialOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Lobatto
CALL OK(BaseType_ToChar(poly%lobatto) .EQ. "LobattoInterpolation", &
        "BaseType_ToChar: Lobatto")
CALL OK(BaseType_ToChar(poly%lobatto, isUpper=.TRUE.) .EQ. &
        "LOBATTOINTERPOLATION", "BaseType_ToChar: Lobatto upper")

! Test 2: UnscaledLobatto
CALL OK(BaseType_ToChar(poly%unscaledLobatto) .EQ. &
        "UnscaledLobattoInterpolation", &
        "BaseType_ToChar: UnscaledLobatto")
CALL OK(BaseType_ToChar(poly%unscaledLobatto, isUpper=.TRUE.) .EQ. &
        "UNSCALEDLOBATTOINTERPOLATION", &
        "BaseType_ToChar: UnscaledLobatto upper")

END PROGRAM main

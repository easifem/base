!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: BaseType_ToInteger for Lobatto and UnscaledLobatto

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseType_ToChar
USE BaseInterpolation_Method, ONLY: BaseType_ToInteger
USE BaseType, ONLY: poly => TypePolynomialOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of the Lobatto types
CALL OK(BaseType_ToInteger("Lobatto") .EQ. poly%lobatto, &
        "BaseType_ToInteger: Lobatto")
CALL OK(BaseType_ToInteger("UnscaledLobatto") .EQ. &
        poly%unscaledLobatto, "BaseType_ToInteger: UnscaledLobatto")

! Test 2: round trip through BaseType_ToChar
CALL OK(BaseType_ToInteger(BaseType_ToChar(poly%lobatto)) .EQ. &
        poly%lobatto, "BaseType_ToInteger: Lobatto round trip")
CALL OK(BaseType_ToInteger(BaseType_ToChar(poly%unscaledLobatto)) .EQ. &
        poly%unscaledLobatto, &
        "BaseType_ToInteger: UnscaledLobatto round trip")

END PROGRAM main

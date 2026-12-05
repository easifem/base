!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: InterpolationPoint_ToChar for the plain Gauss family

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names in mixed and upper case
CALL Check(ip%Gauss, "Gauss", "GAUSS")
CALL Check(ip%GaussLobatto, "GaussLobatto", "GAUSSLOBATTO")
CALL Check(ip%GaussRadau, "GaussRadau", "GAUSSRADAU")
CALL Check(ip%GaussRadauLeft, "GaussRadauLeft", "GAUSSRADAULEFT")
CALL Check(ip%GaussRadauRight, "GaussRadauRight", "GAUSSRADAURIGHT")

CONTAINS

SUBROUTINE Check(name, mixedCase, upperCase)
  INTEGER(I4B), INTENT(IN) :: name
  CHARACTER(*), INTENT(IN) :: mixedCase
  CHARACTER(*), INTENT(IN) :: upperCase

  CALL OK(InterpolationPoint_ToChar(name) .EQ. mixedCase, &
          "ToChar: "//mixedCase)
  CALL OK(InterpolationPoint_ToChar(name, isUpper=.TRUE.) .EQ. &
          upperCase, "ToChar: "//upperCase)
END SUBROUTINE Check

END PROGRAM main

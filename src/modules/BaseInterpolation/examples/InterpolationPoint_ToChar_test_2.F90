!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing InterpolationPoint_ToChar for triangle point codes

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of the triangle points in mixed and upper case
CALL Check(ip%ChenBabuska, "ChenBabuska", "CHENBABUSKA")
CALL Check(ip%Hesthaven, "Hesthaven", "HESTHAVEN")
CALL Check(ip%Feket, "Fekete", "FEKETE")
CALL Check(ip%BlythPozLegendre, "BlythPozLegendre", "BLYTHPOZLEGENDRE")
CALL Check(ip%BlythPozChebyshev, "BlythPozChebyshev", &
           "BLYTHPOZCHEBYSHEV")
CALL Check(ip%IsaacLegendre, "IsaacLegendre", "ISAACLEGENDRE")
CALL Check(ip%IsaacChebyshev, "IsaacChebyshev", "ISAACCHEBYSHEV")

! Test 2: an unknown code gives an empty string and does not stop
CALL OK(LEN(InterpolationPoint_ToChar(-999_I4B)) .EQ. 0, &
        "ToChar: unknown code gives empty string")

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

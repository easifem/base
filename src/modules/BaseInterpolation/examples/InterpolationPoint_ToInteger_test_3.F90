!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: InterpolationPoint_ToInteger for the plain Gauss family

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToInteger
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of the plain Gauss family
CALL OK(InterpolationPoint_ToInteger("Gauss") .EQ. ip%Gauss, &
        "ToInteger: Gauss")
CALL OK(InterpolationPoint_ToInteger("GaussLobatto") .EQ. &
        ip%GaussLobatto, "ToInteger: GaussLobatto")
CALL OK(InterpolationPoint_ToInteger("GaussRadau") .EQ. &
        ip%GaussRadau, "ToInteger: GaussRadau")
CALL OK(InterpolationPoint_ToInteger("GaussRadauLeft") .EQ. &
        ip%GaussRadauLeft, "ToInteger: GaussRadauLeft")
CALL OK(InterpolationPoint_ToInteger("GaussRadauRight") .EQ. &
        ip%GaussRadauRight, "ToInteger: GaussRadauRight")

! Test 2: ToChar and ToInteger are inverse for these codes
BLOCK
  INTEGER(I4B) :: names(5), ii

  names = [ip%Gauss, ip%GaussLobatto, ip%GaussRadau, &
           ip%GaussRadauLeft, ip%GaussRadauRight]

  DO ii = 1, SIZE(names)
    CALL OK(InterpolationPoint_ToInteger( &
            InterpolationPoint_ToChar(names(ii))) .EQ. names(ii), &
            "ToInteger: round trip of "// &
            InterpolationPoint_ToChar(names(ii)))
  END DO
END BLOCK

END PROGRAM main

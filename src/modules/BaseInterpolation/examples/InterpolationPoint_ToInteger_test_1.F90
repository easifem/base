!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing InterpolationPoint_ToInteger for all names

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToInteger
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names in mixed case
CALL OK(InterpolationPoint_ToInteger("Center") .EQ. ip%Center, &
        "ToInteger: Center")
CALL OK(InterpolationPoint_ToInteger("Equidistance") .EQ. &
        ip%Equidistance, "ToInteger: Equidistance")
CALL OK(InterpolationPoint_ToInteger("GaussLegendre") .EQ. &
        ip%GaussLegendre, "ToInteger: GaussLegendre")

! Test 2: names in lower and upper case, trailing blanks
CALL OK(InterpolationPoint_ToInteger("gausschebyshevlobatto") .EQ. &
        ip%GaussChebyshevLobatto, "ToInteger: lower case")
CALL OK(InterpolationPoint_ToInteger("GAUSSJACOBIRADAULEFT") .EQ. &
        ip%GaussJacobiRadauLeft, "ToInteger: upper case")
CALL OK(InterpolationPoint_ToInteger("Center   ") .EQ. ip%Center, &
        "ToInteger: trailing blanks")

! Test 3: an unknown name gives -1
CALL OK(InterpolationPoint_ToInteger("unknown") .EQ. -1, &
        "ToInteger: unknown name")
CALL OK(InterpolationPoint_ToInteger("") .EQ. -1, &
        "ToInteger: empty name")

! Test 4: the whole name is compared
CALL OK(InterpolationPoint_ToInteger("GaussLeg") .EQ. -1, &
        "ToInteger: part of a name")

! Test 5: ToChar and ToInteger are inverse of each other
BLOCK
  INTEGER(I4B) :: names(22), ii

  names = [ip%Center, ip%Equidistance, &
           ip%GaussLegendre, ip%GaussLegendreLobatto, &
           ip%GaussLegendreRadau, ip%GaussLegendreRadauLeft, &
           ip%GaussLegendreRadauRight, &
           ip%GaussChebyshev, ip%GaussChebyshevLobatto, &
           ip%GaussChebyshevRadau, ip%GaussChebyshevRadauLeft, &
           ip%GaussChebyshevRadauRight, &
           ip%GaussJacobi, ip%GaussJacobiLobatto, &
           ip%GaussJacobiRadau, ip%GaussJacobiRadauLeft, &
           ip%GaussJacobiRadauRight, &
           ip%GaussUltraspherical, ip%GaussUltrasphericalLobatto, &
           ip%GaussUltrasphericalRadau, ip%GaussUltrasphericalRadauLeft, &
           ip%GaussUltrasphericalRadauRight]

  DO ii = 1, SIZE(names)
    CALL OK(InterpolationPoint_ToInteger( &
            InterpolationPoint_ToChar(names(ii))) .EQ. names(ii), &
            "ToInteger: round trip of "// &
            InterpolationPoint_ToChar(names(ii)))
  END DO
END BLOCK

END PROGRAM main

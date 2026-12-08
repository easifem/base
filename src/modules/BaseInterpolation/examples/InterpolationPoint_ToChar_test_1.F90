!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing InterpolationPoint_ToChar with and without isUpper

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: points without a family
CALL Check(ip%Center, "Center", "CENTER")
CALL Check(ip%Equidistance, "Equidistance", "EQUIDISTANCE")

! Test 2: Gauss-Legendre points
CALL Check(ip%GaussLegendre, "GaussLegendre", "GAUSSLEGENDRE")
CALL Check(ip%GaussLegendreLobatto, "GaussLegendreLobatto", &
           "GAUSSLEGENDRELOBATTO")
CALL Check(ip%GaussLegendreRadau, "GaussLegendreRadau", &
           "GAUSSLEGENDRERADAU")
CALL Check(ip%GaussLegendreRadauLeft, "GaussLegendreRadauLeft", &
           "GAUSSLEGENDRERADAULEFT")
CALL Check(ip%GaussLegendreRadauRight, "GaussLegendreRadauRight", &
           "GAUSSLEGENDRERADAURIGHT")

! Test 3: Gauss-Chebyshev points
CALL Check(ip%GaussChebyshev, "GaussChebyshev", "GAUSSCHEBYSHEV")
CALL Check(ip%GaussChebyshevLobatto, "GaussChebyshevLobatto", &
           "GAUSSCHEBYSHEVLOBATTO")
CALL Check(ip%GaussChebyshevRadau, "GaussChebyshevRadau", &
           "GAUSSCHEBYSHEVRADAU")
CALL Check(ip%GaussChebyshevRadauLeft, "GaussChebyshevRadauLeft", &
           "GAUSSCHEBYSHEVRADAULEFT")
CALL Check(ip%GaussChebyshevRadauRight, "GaussChebyshevRadauRight", &
           "GAUSSCHEBYSHEVRADAURIGHT")

! Test 4: Gauss-Jacobi points
CALL Check(ip%GaussJacobi, "GaussJacobi", "GAUSSJACOBI")
CALL Check(ip%GaussJacobiLobatto, "GaussJacobiLobatto", &
           "GAUSSJACOBILOBATTO")
CALL Check(ip%GaussJacobiRadau, "GaussJacobiRadau", "GAUSSJACOBIRADAU")
CALL Check(ip%GaussJacobiRadauLeft, "GaussJacobiRadauLeft", &
           "GAUSSJACOBIRADAULEFT")
CALL Check(ip%GaussJacobiRadauRight, "GaussJacobiRadauRight", &
           "GAUSSJACOBIRADAURIGHT")

! Test 5: Gauss-Ultraspherical points
CALL Check(ip%GaussUltraspherical, "GaussUltraspherical", &
           "GAUSSULTRASPHERICAL")
CALL Check(ip%GaussUltrasphericalLobatto, "GaussUltrasphericalLobatto", &
           "GAUSSULTRASPHERICALLOBATTO")
CALL Check(ip%GaussUltrasphericalRadau, "GaussUltrasphericalRadau", &
           "GAUSSULTRASPHERICALRADAU")
CALL Check(ip%GaussUltrasphericalRadauLeft, &
           "GaussUltrasphericalRadauLeft", &
           "GAUSSULTRASPHERICALRADAULEFT")
CALL Check(ip%GaussUltrasphericalRadauRight, &
           "GaussUltrasphericalRadauRight", &
           "GAUSSULTRASPHERICALRADAURIGHT")

CONTAINS

! Compares the name of a point type with both expected spellings
SUBROUTINE Check(name, mixedCase, upperCase)
  INTEGER(I4B), INTENT(IN) :: name
  !! integer name of the point type
  CHARACTER(*), INTENT(IN) :: mixedCase
  !! expected name, default spelling
  CHARACTER(*), INTENT(IN) :: upperCase
  !! expected name in upper case

  CALL OK(InterpolationPoint_ToChar(name) .EQ. mixedCase, &
          "ToChar: "//mixedCase)
  CALL OK(InterpolationPoint_ToChar(name, isUpper=.FALSE.) .EQ. &
          mixedCase, "ToChar: isUpper is false, "//mixedCase)
  CALL OK(InterpolationPoint_ToChar(name, isUpper=.TRUE.) .EQ. &
          upperCase, "ToChar: isUpper is true, "//upperCase)
END SUBROUTINE Check

END PROGRAM main

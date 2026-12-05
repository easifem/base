!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: InterpolationPoint_ToInteger round trip for every point code

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToInteger
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: codes(34) = [ &
                           ip%Center, ip%Equidistance, &
                           ip%Gauss, ip%GaussLobatto, ip%GaussRadau, &
                           ip%GaussRadauLeft, ip%GaussRadauRight, &
                           ip%GaussLegendre, ip%GaussLegendreLobatto, &
                           ip%GaussLegendreRadau, &
                           ip%GaussLegendreRadauLeft, &
                           ip%GaussLegendreRadauRight, &
                           ip%GaussChebyshev, ip%GaussChebyshevLobatto, &
                           ip%GaussChebyshevRadau, &
                           ip%GaussChebyshevRadauLeft, &
                           ip%GaussChebyshevRadauRight, &
                           ip%GaussJacobi, ip%GaussJacobiLobatto, &
                           ip%GaussJacobiRadau, ip%GaussJacobiRadauLeft, &
                           ip%GaussJacobiRadauRight, &
                           ip%GaussUltraspherical, &
                           ip%GaussUltrasphericalLobatto, &
                           ip%GaussUltrasphericalRadau, &
                           ip%GaussUltrasphericalRadauLeft, &
                           ip%GaussUltrasphericalRadauRight, &
                           ip%ChenBabuska, ip%Hesthaven, ip%Feket, &
                           ip%BlythPozLegendre, ip%BlythPozChebyshev, &
                           ip%IsaacLegendre, ip%IsaacChebyshev]
INTEGER(I4B) :: ii

! Test 1: every code has a name, and the name gives the code back
DO ii = 1, SIZE(codes)
  CALL OK(LEN(InterpolationPoint_ToChar(codes(ii))) .GT. 0, &
          "ToChar: name of code "//InterpolationPoint_ToChar(codes(ii)))
  CALL OK(InterpolationPoint_ToInteger( &
          InterpolationPoint_ToChar(codes(ii))) .EQ. codes(ii), &
          "ToInteger: round trip of "// &
          InterpolationPoint_ToChar(codes(ii)))
END DO

! Test 2: the short names give their own codes, not -1
CALL OK(InterpolationPoint_ToInteger("GaussRadauRight") .EQ. &
        ip%GaussRadauRight, "ToInteger: GaussRadauRight")
CALL OK(InterpolationPoint_ToInteger("GaussLobatto") .EQ. &
        ip%GaussLobatto, "ToInteger: GaussLobatto")

! Test 3: an unknown name prints an error and gives -1
CALL OK(InterpolationPoint_ToInteger("NotAPointName") .EQ. -1, &
        "ToInteger: unknown name gives -1")

END PROGRAM main

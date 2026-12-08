!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing InterpolationPoint_ToString against ToChar

PROGRAM main
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToChar
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToString
USE BaseType, ONLY: ip => TypeQuadratureOpt
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(String) :: astr

! Test 1: default spelling
astr = InterpolationPoint_ToString(ip%GaussLegendreLobatto)
CALL OK(astr%chars() .EQ. "GaussLegendreLobatto", &
        "ToString: GaussLegendreLobatto")

! Test 2: upper case
astr = InterpolationPoint_ToString(ip%Equidistance, isUpper=.TRUE.)
CALL OK(astr%chars() .EQ. "EQUIDISTANCE", "ToString: EQUIDISTANCE")

! Test 3: same text as InterpolationPoint_ToChar
astr = InterpolationPoint_ToString(ip%GaussJacobi, isUpper=.FALSE.)
CALL OK(astr%chars() .EQ. InterpolationPoint_ToChar(ip%GaussJacobi), &
        "ToString: same as ToChar")

END PROGRAM main

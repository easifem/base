!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseInterpolation_ToString against ToChar

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolation_ToChar
USE BaseInterpolation_Method, ONLY: BaseInterpolation_ToString
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeInterpolation_) :: lagrange
TYPE(OrthogonalInterpolation_) :: orthogonal
TYPE(String) :: astr

! Test 1: default spelling
astr = BaseInterpolation_ToString(lagrange)
CALL OK(astr%chars() .EQ. "LagrangeInterpolation", "ToString: Lagrange")

! Test 2: upper case
astr = BaseInterpolation_ToString(orthogonal, isUpper=.TRUE.)
CALL OK(astr%chars() .EQ. "ORTHOGONALINTERPOLATION", &
        "ToString: ORTHOGONAL")

! Test 3: same text as BaseInterpolation_ToChar
astr = BaseInterpolation_ToString(orthogonal, isUpper=.FALSE.)
CALL OK(astr%chars() .EQ. BaseInterpolation_ToChar(orthogonal), &
        "ToString: same as ToChar")

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: BaseType_ToInteger with leading blanks

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseType_ToInteger
USE BaseType, ONLY: poly => TypePolynomialOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: leading blanks are ignored
CALL OK(BaseType_ToInteger(" Legendre") .EQ. poly%legendre, &
        "BaseType_ToInteger: leading blanks")

! Test 2: a name of exactly four characters
CALL OK(BaseType_ToInteger("cheb") .EQ. poly%chebyshev, &
        "BaseType_ToInteger: four characters")

END PROGRAM main

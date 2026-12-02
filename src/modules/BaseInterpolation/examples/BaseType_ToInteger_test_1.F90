!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseType_ToInteger for all names

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseType_ToChar
USE BaseInterpolation_Method, ONLY: BaseType_ToInteger
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: every name gives the integer of TypePolynomialOpt
CALL OK(BaseType_ToInteger("Monomial") .EQ. poly%monomial, &
        "BaseType_ToInteger: Monomial")
CALL OK(BaseType_ToInteger("Lagrange") .EQ. poly%lagrange, &
        "BaseType_ToInteger: Lagrange")
CALL OK(BaseType_ToInteger("Serendipity") .EQ. poly%serendipity, &
        "BaseType_ToInteger: Serendipity")
CALL OK(BaseType_ToInteger("Hermit") .EQ. poly%hermit, &
        "BaseType_ToInteger: Hermit")
CALL OK(BaseType_ToInteger("Hierarchy") .EQ. poly%hierarchical, &
        "BaseType_ToInteger: Hierarchy")
CALL OK(BaseType_ToInteger("Heirarchy") .EQ. poly%hierarchical, &
        "BaseType_ToInteger: Heirarchy, old spelling")
CALL OK(BaseType_ToInteger("Orthogonal") .EQ. poly%orthogonal, &
        "BaseType_ToInteger: Orthogonal")
CALL OK(BaseType_ToInteger("Legendre") .EQ. poly%legendre, &
        "BaseType_ToInteger: Legendre")
CALL OK(BaseType_ToInteger("Jacobi") .EQ. poly%jacobi, &
        "BaseType_ToInteger: Jacobi")
CALL OK(BaseType_ToInteger("Ultraspherical") .EQ. &
        poly%ultraspherical, "BaseType_ToInteger: Ultraspherical")
CALL OK(BaseType_ToInteger("Chebyshev") .EQ. poly%chebyshev, &
        "BaseType_ToInteger: Chebyshev")

! Test 2: four letters are enough, in any case
CALL OK(BaseType_ToInteger("cheb") .EQ. poly%chebyshev, &
        "BaseType_ToInteger: cheb")
CALL OK(BaseType_ToInteger("LEGENDREINTERPOLATION") .EQ. &
        poly%legendre, "BaseType_ToInteger: upper case")

! Test 3: BaseType_ToChar and BaseType_ToInteger are inverse of each other
BLOCK
  INTEGER(I4B) :: names(10), ii

  names = [poly%monomial, poly%lagrange, poly%serendipity, poly%hermit, &
           poly%hierarchical, poly%orthogonal, poly%legendre, &
           poly%jacobi, poly%ultraspherical, poly%chebyshev]

  DO ii = 1, SIZE(names)
    CALL OK(BaseType_ToInteger(BaseType_ToChar(names(ii))) .EQ. &
            names(ii), &
            "BaseType_ToInteger: round trip of "// &
            BaseType_ToChar(names(ii)))
  END DO
END BLOCK

END PROGRAM main

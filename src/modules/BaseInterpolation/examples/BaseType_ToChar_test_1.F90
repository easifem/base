!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseType_ToChar with and without isUpper

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseType_ToChar
USE BaseType, ONLY: poly => TypePolynomialOpt
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

LOGICAL(LGT), PARAMETER :: yes = .TRUE.

! Test 1: default spelling
CALL OK(BaseType_ToChar(poly%monomial) .EQ. "Monomial", &
        "BaseType_ToChar: Monomial")
CALL OK(BaseType_ToChar(poly%lagrange) .EQ. "LagrangeInterpolation", &
        "BaseType_ToChar: Lagrange")
CALL OK(BaseType_ToChar(poly%serendipity) .EQ. &
        "SerendipityInterpolation", "BaseType_ToChar: Serendipity")
CALL OK(BaseType_ToChar(poly%hermit) .EQ. "HermitInterpolation", &
        "BaseType_ToChar: Hermit")
CALL OK(BaseType_ToChar(poly%hierarchical) .EQ. &
        "HierarchyInterpolation", "BaseType_ToChar: Hierarchy")
CALL OK(BaseType_ToChar(poly%orthogonal) .EQ. &
        "OrthogonalInterpolation", "BaseType_ToChar: Orthogonal")
CALL OK(BaseType_ToChar(poly%legendre) .EQ. "LegendreInterpolation", &
        "BaseType_ToChar: Legendre")
CALL OK(BaseType_ToChar(poly%jacobi) .EQ. "JacobiInterpolation", &
        "BaseType_ToChar: Jacobi")
CALL OK(BaseType_ToChar(poly%ultraspherical) .EQ. &
        "UltrasphericalInterpolation", "BaseType_ToChar: Ultraspherical")
CALL OK(BaseType_ToChar(poly%chebyshev) .EQ. &
        "ChebyshevInterpolation", "BaseType_ToChar: Chebyshev")

! Test 2: upper case
CALL OK(BaseType_ToChar(poly%monomial, isUpper=yes) .EQ. "MONOMIAL", &
        "BaseType_ToChar: MONOMIAL")
CALL OK(BaseType_ToChar(poly%lagrange, isUpper=yes) .EQ. &
        "LAGRANGEINTERPOLATION", "BaseType_ToChar: LAGRANGE")
CALL OK(BaseType_ToChar(poly%serendipity, isUpper=yes) .EQ. &
        "SERENDIPITYINTERPOLATION", "BaseType_ToChar: SERENDIPITY")
CALL OK(BaseType_ToChar(poly%hermit, isUpper=yes) .EQ. &
        "HERMITINTERPOLATION", "BaseType_ToChar: HERMIT")
CALL OK(BaseType_ToChar(poly%hierarchical, isUpper=yes) .EQ. &
        "HIERARCHYINTERPOLATION", "BaseType_ToChar: HIERARCHY")
CALL OK(BaseType_ToChar(poly%orthogonal, isUpper=yes) .EQ. &
        "ORTHOGONALINTERPOLATION", "BaseType_ToChar: ORTHOGONAL")
CALL OK(BaseType_ToChar(poly%legendre, isUpper=yes) .EQ. &
        "LEGENDREINTERPOLATION", "BaseType_ToChar: LEGENDRE")
CALL OK(BaseType_ToChar(poly%jacobi, isUpper=yes) .EQ. &
        "JACOBIINTERPOLATION", "BaseType_ToChar: JACOBI")
CALL OK(BaseType_ToChar(poly%ultraspherical, isUpper=yes) .EQ. &
        "ULTRASPHERICALINTERPOLATION", "BaseType_ToChar: ULTRASPHERICAL")
CALL OK(BaseType_ToChar(poly%chebyshev, isUpper=yes) .EQ. &
        "CHEBYSHEVINTERPOLATION", "BaseType_ToChar: CHEBYSHEV")

! Test 3: isUpper=.FALSE. is the default
CALL OK(BaseType_ToChar(poly%jacobi, isUpper=.FALSE.) .EQ. &
        "JacobiInterpolation", "BaseType_ToChar: isUpper is false")

END PROGRAM main

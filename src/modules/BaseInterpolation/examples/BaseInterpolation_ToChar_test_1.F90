!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseInterpolation_ToChar with and without isUpper

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolation_FromString
USE BaseInterpolation_Method, ONLY: BaseInterpolation_ToChar
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: HierarchyInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE BaseType, ONLY: SerendipityInterpolation_
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeInterpolation_) :: lagrange
TYPE(SerendipityInterpolation_) :: serendipity
TYPE(HermitInterpolation_) :: hermit
TYPE(HierarchyInterpolation_) :: hierarchy
TYPE(OrthogonalInterpolation_) :: orthogonal

LOGICAL(LGT), PARAMETER :: yes = .TRUE., no = .FALSE.

! Test 1: default spelling
CALL OK(BaseInterpolation_ToChar(lagrange) .EQ. &
        "LagrangeInterpolation", "ToChar: Lagrange")
CALL OK(BaseInterpolation_ToChar(serendipity) .EQ. &
        "SerendipityInterpolation", "ToChar: Serendipity")
CALL OK(BaseInterpolation_ToChar(hermit) .EQ. &
        "HermitInterpolation", "ToChar: Hermit")
CALL OK(BaseInterpolation_ToChar(hierarchy) .EQ. &
        "HierarchyInterpolation", "ToChar: Hierarchy")
CALL OK(BaseInterpolation_ToChar(orthogonal) .EQ. &
        "OrthogonalInterpolation", "ToChar: Orthogonal")

! Test 2: upper case
CALL OK(BaseInterpolation_ToChar(lagrange, isUpper=yes) .EQ. &
        "LAGRANGEINTERPOLATION", "ToChar: LAGRANGE")
CALL OK(BaseInterpolation_ToChar(serendipity, isUpper=yes) .EQ. &
        "SERENDIPITYINTERPOLATION", "ToChar: SERENDIPITY")
CALL OK(BaseInterpolation_ToChar(hermit, isUpper=yes) .EQ. &
        "HERMITINTERPOLATION", "ToChar: HERMIT")
CALL OK(BaseInterpolation_ToChar(hierarchy, isUpper=yes) .EQ. &
        "HIERARCHYINTERPOLATION", "ToChar: HIERARCHY")
CALL OK(BaseInterpolation_ToChar(orthogonal, isUpper=yes) .EQ. &
        "ORTHOGONALINTERPOLATION", "ToChar: ORTHOGONAL")

! Test 3: isUpper=.FALSE. is the default
CALL OK(BaseInterpolation_ToChar(hermit, isUpper=no) .EQ. &
        BaseInterpolation_ToChar(hermit), "ToChar: isUpper is false")

! Test 4: the length has no trailing blanks
CALL OK(LEN(BaseInterpolation_ToChar(hermit)) .EQ. 19, "ToChar: length")

! Test 5: the name can be read back
BLOCK
  CLASS(BaseInterpolation_), ALLOCATABLE :: obj
  CALL BaseInterpolation_FromString( &
    obj, BaseInterpolation_ToChar(hierarchy))
  CALL OK(SAME_TYPE_AS(obj, hierarchy), "ToChar: round trip")
END BLOCK

END PROGRAM main

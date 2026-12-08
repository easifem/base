!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseInterpolation_ToInteger for all types

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolation_FromInteger
USE BaseInterpolation_Method, ONLY: BaseInterpolation_ToInteger
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: HierarchyInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE BaseType, ONLY: poly => TypePolynomialOpt
USE BaseType, ONLY: SerendipityInterpolation_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeInterpolation_) :: lagrange
TYPE(SerendipityInterpolation_) :: serendipity
TYPE(HermitInterpolation_) :: hermit
TYPE(HierarchyInterpolation_) :: hierarchy
TYPE(OrthogonalInterpolation_) :: orthogonal

! Test 1: every type gives the integer of TypePolynomialOpt
CALL OK(BaseInterpolation_ToInteger(lagrange) .EQ. poly%lagrange, &
        "ToInteger: lagrange")
CALL OK(BaseInterpolation_ToInteger(serendipity) .EQ. &
        poly%serendipity, "ToInteger: serendipity")
CALL OK(BaseInterpolation_ToInteger(hermit) .EQ. poly%hermit, &
        "ToInteger: hermit")
CALL OK(BaseInterpolation_ToInteger(hierarchy) .EQ. &
        poly%hierarchical, "ToInteger: hierarchical")
CALL OK(BaseInterpolation_ToInteger(orthogonal) .EQ. &
        poly%orthogonal, "ToInteger: orthogonal")

! Test 2: FromInteger and ToInteger are inverse of each other
BLOCK
  CLASS(BaseInterpolation_), ALLOCATABLE :: obj
  INTEGER(I4B) :: names(5), ii

  names = [poly%lagrange, poly%serendipity, poly%hermit, &
           poly%hierarchical, poly%orthogonal]

  DO ii = 1, SIZE(names)
    CALL BaseInterpolation_FromInteger(obj, names(ii))
    CALL OK(BaseInterpolation_ToInteger(obj) .EQ. names(ii), &
            "ToInteger: round trip")
  END DO
END BLOCK

END PROGRAM main

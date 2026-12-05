!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: BaseInterpolation_FromString with leading blanks

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolation_FromString
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseInterpolation_), ALLOCATABLE :: obj
TYPE(HermitInterpolation_) :: hermit
TYPE(OrthogonalInterpolation_) :: orthogonal

! Test 1: leading blanks are ignored
CALL BaseInterpolation_FromString(obj, "   Orthogonal")
CALL OK(SAME_TYPE_AS(obj, orthogonal), "FromString: leading blanks")

! Test 2: a name of exactly four characters
CALL BaseInterpolation_FromString(obj, "HERM")
CALL OK(SAME_TYPE_AS(obj, hermit), "FromString: four characters")

DEALLOCATE (obj)
END PROGRAM main

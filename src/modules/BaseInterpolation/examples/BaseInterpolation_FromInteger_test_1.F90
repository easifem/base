!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseInterpolation_FromInteger for all types

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolation_FromInteger
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: HierarchyInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE BaseType, ONLY: poly => TypePolynomialOpt
USE BaseType, ONLY: SerendipityInterpolation_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseInterpolation_), ALLOCATABLE :: obj
TYPE(LagrangeInterpolation_) :: lagrange
TYPE(SerendipityInterpolation_) :: serendipity
TYPE(HermitInterpolation_) :: hermit
TYPE(HierarchyInterpolation_) :: hierarchy
TYPE(OrthogonalInterpolation_) :: orthogonal

! Test 1: an unallocated object is allocated
CALL BaseInterpolation_FromInteger(obj, poly%lagrange)
CALL OK(ALLOCATED(obj), "FromInteger: obj is allocated")
CALL OK(SAME_TYPE_AS(obj, lagrange), "FromInteger: lagrange")

! Test 2: an allocated object changes its type
CALL BaseInterpolation_FromInteger(obj, poly%serendipity)
CALL OK(SAME_TYPE_AS(obj, serendipity), "FromInteger: serendipity")

CALL BaseInterpolation_FromInteger(obj, poly%hermit)
CALL OK(SAME_TYPE_AS(obj, hermit), "FromInteger: hermit")

CALL BaseInterpolation_FromInteger(obj, poly%hierarchical)
CALL OK(SAME_TYPE_AS(obj, hierarchy), "FromInteger: hierarchical")

CALL BaseInterpolation_FromInteger(obj, poly%orthogonal)
CALL OK(SAME_TYPE_AS(obj, orthogonal), "FromInteger: orthogonal")

DEALLOCATE (obj)
END PROGRAM main

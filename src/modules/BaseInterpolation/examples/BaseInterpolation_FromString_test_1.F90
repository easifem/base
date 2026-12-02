!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseInterpolation_FromString for all types

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolation_FromString
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: HierarchyInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE BaseType, ONLY: SerendipityInterpolation_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseInterpolation_), ALLOCATABLE :: obj
TYPE(LagrangeInterpolation_) :: lagrange
TYPE(SerendipityInterpolation_) :: serendipity
TYPE(HermitInterpolation_) :: hermit
TYPE(HierarchyInterpolation_) :: hierarchy
TYPE(OrthogonalInterpolation_) :: orthogonal

! Test 1: an unallocated object is allocated to the named type
CALL BaseInterpolation_FromString(obj, "Lagrange")
CALL OK(ALLOCATED(obj), "FromString: obj is allocated")
CALL OK(SAME_TYPE_AS(obj, lagrange), "FromString: Lagrange")

! Test 2: an allocated object changes its type
CALL BaseInterpolation_FromString(obj, "Serendipity")
CALL OK(SAME_TYPE_AS(obj, serendipity), "FromString: Serendipity")

CALL BaseInterpolation_FromString(obj, "Hermit")
CALL OK(SAME_TYPE_AS(obj, hermit), "FromString: Hermit")

CALL BaseInterpolation_FromString(obj, "Hierarchy")
CALL OK(SAME_TYPE_AS(obj, hierarchy), "FromString: Hierarchy")

CALL BaseInterpolation_FromString(obj, "Orthogonal")
CALL OK(SAME_TYPE_AS(obj, orthogonal), "FromString: Orthogonal")

! Test 3: the old spelling of Hierarchy is accepted
CALL BaseInterpolation_FromString(obj, "Heirarchy")
CALL OK(SAME_TYPE_AS(obj, hierarchy), "FromString: Heirarchy")

! Test 4: four letters are enough, in any case
CALL BaseInterpolation_FromString(obj, "lagr")
CALL OK(SAME_TYPE_AS(obj, lagrange), "FromString: lagr")

CALL BaseInterpolation_FromString(obj, "HIERARCHYINTERPOLATION")
CALL OK(SAME_TYPE_AS(obj, hierarchy), "FromString: upper case")

DEALLOCATE (obj)
END PROGRAM main

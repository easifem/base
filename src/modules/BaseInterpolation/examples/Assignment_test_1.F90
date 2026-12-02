!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing ASSIGNMENT(=) for BaseInterpolation_

PROGRAM main
USE BaseInterpolation_Method, ONLY: ASSIGNMENT(=)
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

! Test 1: an unallocated left-hand side takes the type of the right-hand
! side
obj = lagrange
CALL OK(ALLOCATED(obj), "Assignment: obj is allocated")
CALL OK(SAME_TYPE_AS(obj, lagrange), "Assignment: Lagrange")

! Test 2: an allocated left-hand side changes its type
obj = serendipity
CALL OK(SAME_TYPE_AS(obj, serendipity), "Assignment: Serendipity")

obj = hermit
CALL OK(SAME_TYPE_AS(obj, hermit), "Assignment: Hermit")

obj = hierarchy
CALL OK(SAME_TYPE_AS(obj, hierarchy), "Assignment: Hierarchy")

obj = orthogonal
CALL OK(SAME_TYPE_AS(obj, orthogonal), "Assignment: Orthogonal")

! Test 3: both sides are polymorphic
BLOCK
  CLASS(BaseInterpolation_), ALLOCATABLE :: obj2
  obj2 = obj
  CALL OK(SAME_TYPE_AS(obj2, orthogonal), "Assignment: polymorphic")
  CALL OK(SAME_TYPE_AS(obj, orthogonal), &
          "Assignment: source is unchanged")
END BLOCK

DEALLOCATE (obj)
END PROGRAM main

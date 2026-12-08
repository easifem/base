!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing ASSIGNMENT(=) for BaseContinuity_

PROGRAM main
USE BaseContinuity_Method, ONLY: ASSIGNMENT(=)
USE BaseType, ONLY: BaseContinuity_
USE BaseType, ONLY: DG_
USE BaseType, ONLY: H1_
USE BaseType, ONLY: HCURL_
USE BaseType, ONLY: HDIV_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseContinuity_), ALLOCATABLE :: obj
TYPE(H1_) :: h1
TYPE(HDIV_) :: hdiv
TYPE(HCURL_) :: hcurl
TYPE(DG_) :: dg

! Test 1: an unallocated left-hand side takes the type of the right-hand
! side
obj = h1
CALL OK(ALLOCATED(obj), "Assignment: obj is allocated")
CALL OK(SAME_TYPE_AS(obj, h1), "Assignment: H1")

! Test 2: an allocated left-hand side changes its type
obj = hdiv
CALL OK(SAME_TYPE_AS(obj, hdiv), "Assignment: HDiv")

obj = hcurl
CALL OK(SAME_TYPE_AS(obj, hcurl), "Assignment: HCurl")

obj = dg
CALL OK(SAME_TYPE_AS(obj, dg), "Assignment: DG")

! Test 3: both sides are polymorphic
BLOCK
  CLASS(BaseContinuity_), ALLOCATABLE :: obj2
  obj2 = obj
  CALL OK(SAME_TYPE_AS(obj2, dg), "Assignment: polymorphic")
  CALL OK(SAME_TYPE_AS(obj, dg), "Assignment: source is unchanged")
END BLOCK

DEALLOCATE (obj)
END PROGRAM main

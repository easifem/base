!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing self-assignment obj = obj for BaseContinuity_

PROGRAM main
USE BaseContinuity_Method, ONLY: ASSIGNMENT(=)
USE BaseContinuity_Method, ONLY: BaseContinuity_FromString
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

! Test 1: self-assignment keeps the HDiv type
CALL BaseContinuity_FromString(obj, "HDiv")
obj = obj
CALL OK(ALLOCATED(obj), "Assignment: obj = obj keeps obj allocated")
CALL OK(SAME_TYPE_AS(obj, hdiv), "Assignment: obj = obj, HDiv")

! Test 2: self-assignment keeps the other types
CALL BaseContinuity_FromString(obj, "H1")
obj = obj
CALL OK(SAME_TYPE_AS(obj, h1), "Assignment: obj = obj, H1")

CALL BaseContinuity_FromString(obj, "HCurl")
obj = obj
CALL OK(SAME_TYPE_AS(obj, hcurl), "Assignment: obj = obj, HCurl")

CALL BaseContinuity_FromString(obj, "DG")
obj = obj
CALL OK(SAME_TYPE_AS(obj, dg), "Assignment: obj = obj, DG")

DEALLOCATE (obj)
END PROGRAM main

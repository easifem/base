!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseContinuity_FromString for all continuity types

PROGRAM main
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

! Test 1: an unallocated object is allocated to the named type
CALL BaseContinuity_FromString(obj, "H1")
CALL OK(ALLOCATED(obj), "FromString: obj is allocated")
CALL OK(SAME_TYPE_AS(obj, h1), "FromString: H1")

! Test 2: an allocated object changes its type
CALL BaseContinuity_FromString(obj, "HDiv")
CALL OK(SAME_TYPE_AS(obj, hdiv), "FromString: HDiv")

CALL BaseContinuity_FromString(obj, "HCurl")
CALL OK(SAME_TYPE_AS(obj, hcurl), "FromString: HCurl")

CALL BaseContinuity_FromString(obj, "DG")
CALL OK(SAME_TYPE_AS(obj, dg), "FromString: DG")

! Test 3: the case of the letters does not matter
CALL BaseContinuity_FromString(obj, "hdiv")
CALL OK(SAME_TYPE_AS(obj, hdiv), "FromString: hdiv")

CALL BaseContinuity_FromString(obj, "HCURL")
CALL OK(SAME_TYPE_AS(obj, hcurl), "FromString: HCURL")

! Test 4: trailing blanks are ignored
CALL BaseContinuity_FromString(obj, "h1     ")
CALL OK(SAME_TYPE_AS(obj, h1), "FromString: trailing blanks")

DEALLOCATE (obj)
END PROGRAM main

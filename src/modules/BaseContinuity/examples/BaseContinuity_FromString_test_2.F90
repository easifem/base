!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing BaseContinuity_FromString with leading blanks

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

! Test 1: leading blanks are skipped
CALL BaseContinuity_FromString(obj, " H1")
CALL OK(SAME_TYPE_AS(obj, h1), "FromString: ' H1'")

CALL BaseContinuity_FromString(obj, "  hdiv")
CALL OK(SAME_TYPE_AS(obj, hdiv), "FromString: '  hdiv'")

CALL BaseContinuity_FromString(obj, " HCurl ")
CALL OK(SAME_TYPE_AS(obj, hcurl), "FromString: ' HCurl '")

CALL BaseContinuity_FromString(obj, "   DG")
CALL OK(SAME_TYPE_AS(obj, dg), "FromString: '   DG'")

! Test 2: a name of exactly two characters still works
CALL BaseContinuity_FromString(obj, "hd")
CALL OK(SAME_TYPE_AS(obj, hdiv), "FromString: 'hd'")

DEALLOCATE (obj)
END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Testing BaseContinuityPointer_FromString with leading blanks

PROGRAM main
USE BaseContinuity_Method, ONLY: BaseContinuityPointer_FromString
USE BaseType, ONLY: BaseContinuity_
USE BaseType, ONLY: DG_
USE BaseType, ONLY: H1_
USE BaseType, ONLY: HCURL_
USE BaseType, ONLY: HDIV_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseContinuity_), POINTER :: ptr
TYPE(H1_) :: h1
TYPE(HDIV_) :: hdiv
TYPE(HCURL_) :: hcurl
TYPE(DG_) :: dg

! Test 1: leading blanks are skipped
ptr => BaseContinuityPointer_FromString(" H1")
CALL OK(SAME_TYPE_AS(ptr, h1), "Pointer_FromString: ' H1'")
DEALLOCATE (ptr)

ptr => BaseContinuityPointer_FromString("  hdiv")
CALL OK(SAME_TYPE_AS(ptr, hdiv), "Pointer_FromString: '  hdiv'")
DEALLOCATE (ptr)

ptr => BaseContinuityPointer_FromString(" HCurl ")
CALL OK(SAME_TYPE_AS(ptr, hcurl), "Pointer_FromString: ' HCurl '")
DEALLOCATE (ptr)

ptr => BaseContinuityPointer_FromString("   DG")
CALL OK(SAME_TYPE_AS(ptr, dg), "Pointer_FromString: '   DG'")
DEALLOCATE (ptr)

! Test 2: a name of exactly two characters still works
ptr => BaseContinuityPointer_FromString("dg")
CALL OK(SAME_TYPE_AS(ptr, dg), "Pointer_FromString: 'dg'")
DEALLOCATE (ptr)

END PROGRAM main

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseContinuityPointer_FromString for all types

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

! Test 1: the pointer is associated and has the named type. The caller
! owns the pointer and deallocates it.
ptr => BaseContinuityPointer_FromString("H1")
CALL OK(ASSOCIATED(ptr), "Pointer_FromString: associated")
CALL OK(SAME_TYPE_AS(ptr, h1), "Pointer_FromString: H1")
DEALLOCATE (ptr)

! Test 2: other types
ptr => BaseContinuityPointer_FromString("HDiv")
CALL OK(SAME_TYPE_AS(ptr, hdiv), "Pointer_FromString: HDiv")
DEALLOCATE (ptr)

ptr => BaseContinuityPointer_FromString("HCurl")
CALL OK(SAME_TYPE_AS(ptr, hcurl), "Pointer_FromString: HCurl")
DEALLOCATE (ptr)

ptr => BaseContinuityPointer_FromString("DG")
CALL OK(SAME_TYPE_AS(ptr, dg), "Pointer_FromString: DG")
DEALLOCATE (ptr)

! Test 3: the case of the letters does not matter
ptr => BaseContinuityPointer_FromString("hcurl")
CALL OK(SAME_TYPE_AS(ptr, hcurl), "Pointer_FromString: hcurl")
DEALLOCATE (ptr)

! Test 4: every call allocates a new target
BLOCK
  CLASS(BaseContinuity_), POINTER :: ptr2
  ptr => BaseContinuityPointer_FromString("DG")
  ptr2 => BaseContinuityPointer_FromString("H1")
  CALL OK(SAME_TYPE_AS(ptr, dg) .AND. SAME_TYPE_AS(ptr2, h1), &
          "Pointer_FromString: two pointers")
  DEALLOCATE (ptr)
  DEALLOCATE (ptr2)
END BLOCK

END PROGRAM main

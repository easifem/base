!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: BaseInterpolationPointer_FromString with leading blanks

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolationPointer_FromString
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseInterpolation_), POINTER :: ptr
TYPE(LagrangeInterpolation_) :: lagrange
TYPE(HermitInterpolation_) :: hermit

! Test 1: leading blanks are ignored
ptr => BaseInterpolationPointer_FromString("  Lagrange")
CALL OK(SAME_TYPE_AS(ptr, lagrange), &
        "Pointer_FromString: leading blanks")
DEALLOCATE (ptr)

! Test 2: a name of exactly four characters
ptr => BaseInterpolationPointer_FromString("herm")
CALL OK(SAME_TYPE_AS(ptr, hermit), "Pointer_FromString: four characters")
DEALLOCATE (ptr)

END PROGRAM main

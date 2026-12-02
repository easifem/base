!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing BaseInterpolationPointer_FromString for all types

PROGRAM main
USE BaseInterpolation_Method, ONLY: BaseInterpolationPointer_FromString
USE BaseType, ONLY: BaseInterpolation_
USE BaseType, ONLY: HermitInterpolation_
USE BaseType, ONLY: HierarchyInterpolation_
USE BaseType, ONLY: LagrangeInterpolation_
USE BaseType, ONLY: OrthogonalInterpolation_
USE BaseType, ONLY: SerendipityInterpolation_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(BaseInterpolation_), POINTER :: ptr
TYPE(LagrangeInterpolation_) :: lagrange
TYPE(SerendipityInterpolation_) :: serendipity
TYPE(HermitInterpolation_) :: hermit
TYPE(HierarchyInterpolation_) :: hierarchy
TYPE(OrthogonalInterpolation_) :: orthogonal

! Test 1: the pointer is associated and has the named type. The caller
! owns the pointer and deallocates it.
ptr => BaseInterpolationPointer_FromString("Lagrange")
CALL OK(ASSOCIATED(ptr), "Pointer_FromString: associated")
CALL OK(SAME_TYPE_AS(ptr, lagrange), "Pointer_FromString: Lagrange")
DEALLOCATE (ptr)

! Test 2: other types
ptr => BaseInterpolationPointer_FromString("Serendipity")
CALL OK(SAME_TYPE_AS(ptr, serendipity), &
        "Pointer_FromString: Serendipity")
DEALLOCATE (ptr)

ptr => BaseInterpolationPointer_FromString("Hermit")
CALL OK(SAME_TYPE_AS(ptr, hermit), "Pointer_FromString: Hermit")
DEALLOCATE (ptr)

ptr => BaseInterpolationPointer_FromString("Hierarchy")
CALL OK(SAME_TYPE_AS(ptr, hierarchy), "Pointer_FromString: Hierarchy")
DEALLOCATE (ptr)

ptr => BaseInterpolationPointer_FromString("Orthogonal")
CALL OK(SAME_TYPE_AS(ptr, orthogonal), "Pointer_FromString: Orthogonal")
DEALLOCATE (ptr)

! Test 3: the old spelling of Hierarchy is accepted
ptr => BaseInterpolationPointer_FromString("Heirarchy")
CALL OK(SAME_TYPE_AS(ptr, hierarchy), "Pointer_FromString: Heirarchy")
DEALLOCATE (ptr)

! Test 4: the case of the letters does not matter
ptr => BaseInterpolationPointer_FromString("orthogonal")
CALL OK(SAME_TYPE_AS(ptr, orthogonal), "Pointer_FromString: lower case")
DEALLOCATE (ptr)

END PROGRAM main

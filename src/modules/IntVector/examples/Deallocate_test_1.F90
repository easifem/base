!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing DEALLOCATE of IntVector_
!
! A deallocated IntVector_ is empty and has total dimension 1, as a
! new one does.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: ASSIGNMENT(=)
USE IntVector_Method, ONLY: Capacity
USE IntVector_Method, ONLY: DEALLOCATE
USE IntVector_Method, ONLY: GetTotalDimension
USE IntVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IntVector_) :: a, b, c

b = [1_I4B, 2_I4B]
CALL DEALLOCATE (b)

! Test 1: the deallocated object is empty
CALL OK(.NOT. ALLOCATED(b%val), "Deallocate: val not allocated")
CALL OK(Size(b) .EQ. 0, "Deallocate: Size = 0")
CALL OK(Capacity(b) .EQ. 0, "Deallocate: Capacity = 0")

! Test 2: total dimension is 1, as for a new object
CALL OK(GetTotalDimension(b) .EQ. GetTotalDimension(a), &
        "Deallocate: same tDimension as a new object")
CALL OK(GetTotalDimension(b) .EQ. 1, "Deallocate: tDimension = 1")

! Test 3: a copy of the deallocated object has total dimension 1
c = b
CALL OK(GetTotalDimension(c) .EQ. 1, "Deallocate: copy, tDimension = 1")

END PROGRAM main

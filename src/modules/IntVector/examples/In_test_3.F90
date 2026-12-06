!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing .IN. and GetIndex with an empty IntVector_
!
! An empty IntVector_ has no allocated val. The searches must give
! the right answer without taking a section of val.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: ASSIGNMENT(=)
USE IntVector_Method, ONLY: DEALLOCATE
USE IntVector_Method, ONLY: GetIndex
USE IntVector_Method, ONLY: OPERATOR(.IN.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(IntVector_) :: empty, obj

obj = [1_I4B, 2_I4B, 3_I4B]

! Test 1: an empty obj1 is in any obj2
CALL OK(empty .IN. obj, ".IN.: empty in [1, 2, 3]")
CALL OK(empty .IN. empty, ".IN.: empty in empty")

! Test 2: a non-empty obj1 is not in an empty obj2
CALL OK(.NOT. (obj .IN. empty), ".IN.: [1, 2, 3] not in empty")

! Test 3: an integer is not in an empty obj
CALL OK(.NOT. (1_I4B .IN. empty), ".IN.: 1 not in empty")

! Test 4: GetIndex of an empty obj is 0
CALL OK(GetIndex(empty, 1_I4B) .EQ. 0, "GetIndex: empty gives 0")

! Test 5: a deallocated obj behaves as an empty one
CALL DEALLOCATE (obj)
CALL OK(.NOT. (2_I4B .IN. obj), ".IN.: 2 not in deallocated")
CALL OK(GetIndex(obj, 2_I4B) .EQ. 0, "GetIndex: deallocated gives 0")

END PROGRAM main

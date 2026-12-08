!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that Append at least doubles a full IntVector_
!
! A full `obj%val` grows by `MAX(capacity, 10)` for a scalar and by
! `MAX(capacity, SIZE(VALUE))` for an array. Appending n values one at
! a time then costs O(n) copies in total.

PROGRAM main
USE BaseType, ONLY: IntVector_
USE GlobalData, ONLY: I4B
USE IntVector_Method, ONLY: ASSIGNMENT(=)
USE IntVector_Method, ONLY: Append
USE IntVector_Method, ONLY: Capacity
USE IntVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: scalar appends give capacity 10, 20, 40, 80
BLOCK
  TYPE(IntVector_) :: obj
  INTEGER(I4B) :: ii, ref(41)
  DO ii = 1, 41
    CALL Append(obj, ii)
    ref(ii) = ii
  END DO
  CALL OK(Capacity(obj) .EQ. 80, "Append: 41 entries, capacity 80")
  CALL OK(Size(obj) .EQ. 41, "Append: 41 entries, Size")
  CALL OK(ALL(obj%val(1:41) .EQ. ref), "Append: 41 entries, values")
END BLOCK

! Test 2: a small array on a full obj doubles the capacity
BLOCK
  TYPE(IntVector_) :: obj
  obj = [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B]
  CALL Append(obj, [6_I4B, 7_I4B])
  CALL OK(Capacity(obj) .EQ. 10, "Append: small array, capacity 10")
  CALL OK(Size(obj) .EQ. 7, "Append: small array, Size")
  CALL OK(ALL(obj%val(1:7) .EQ. [1, 2, 3, 4, 5, 6, 7]), &
          "Append: small array, values")
END BLOCK

! Test 3: a large array on a full obj grows by SIZE(VALUE)
BLOCK
  TYPE(IntVector_) :: obj
  obj = [1_I4B, 2_I4B]
  CALL Append(obj, [3_I4B, 4_I4B, 5_I4B, 6_I4B, 7_I4B])
  CALL OK(Capacity(obj) .EQ. 7, "Append: large array, capacity 7")
  CALL OK(ALL(obj%val(1:7) .EQ. [1, 2, 3, 4, 5, 6, 7]), &
          "Append: large array, values")
END BLOCK

END PROGRAM main

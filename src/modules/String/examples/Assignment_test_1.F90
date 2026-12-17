!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Testing String = String when the right side has no value

PROGRAM main
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE :: Container_
  TYPE(String) :: name
END TYPE Container_

TYPE(String) :: a, b, unset
TYPE(Container_) :: box, emptyBox

! Test 1: the value is copied
b = "new text"
a = "old text"
a = b
CALL OK(a%chars() .EQ. "new text", "a = b: value is copied")
CALL OK(b%chars() .EQ. "new text", "a = b: b is not changed")

! Test 2: an unset right side clears the left side
a = "old text"
a = unset
CALL OK(.NOT. a%is_allocated(), "a = unset: a has no value")
CALL OK(.NOT. unset%is_allocated(), "a = unset: unset is not changed")

! Test 3: both sides have no value
a = unset
CALL OK(.NOT. a%is_allocated(), "unset = unset: a has no value")

! Test 4: an empty text is a value
b = ""
a = "old text"
a = b
CALL OK(a%is_allocated(), "a = empty text: a has a value")
CALL OK(LEN(a%chars()) .EQ. 0, "a = empty text: length is zero")

! Test 5: self assignment keeps the value
a = "old text"
a = a
CALL OK(a%chars() .EQ. "old text", "a = a: value is kept")

! Test 6: intrinsic assignment of a type with a String component
box%name = "old text"
box = emptyBox
CALL OK(.NOT. box%name%is_allocated(), "box = emptyBox: name is cleared")

END PROGRAM main

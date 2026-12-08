!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Arr2Str

PROGRAM main
USE System_Utility, ONLY: Arr2Str
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1) :: array(5), empty(0)

! Test 1: the string has the size of the array
array = ["a", "b", "c", "d", "e"]
CALL OK(Arr2Str(array) .EQ. "abcde", "Arr2Str: string")
CALL OK(LEN(Arr2Str(array)) .EQ. 5, "Arr2Str: length")

! Test 2: stops at the null character; the rest is blank
array(3) = CHAR(0)
CALL OK(Arr2Str(array) .EQ. "ab   ", "Arr2Str: null character")

! Test 3: an empty array
CALL OK(LEN(Arr2Str(empty)) .EQ. 0, "Arr2Str: empty array")
END PROGRAM main
